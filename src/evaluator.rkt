#lang racket

(provide (all-defined-out))

(require "ast.rkt" "utils.rkt")

(define global-env (make-hash))

(define (lambda-clear)
  (hash-clear! global-env)
  (hash-clear! normalize-cache)
  (hash-clear! canonical-index)
  (hash-clear! name->canonical))

; scope tracks the lexically enclosing abstraction args (innermost first) so
; that variable references are resolved to a stack index (or a global lookup)
; once, at compile time, instead of walking a name-keyed chain on every access.
(define (compile-e e [scope null])
  (cond [(binding? e)
         (let ([name (binding-name e)]
               [ce (compile-e (binding-e e) null)])
           (lambda (env)
             (let*-values ([(v) (ce env)]
                           [(v* complete?) (normalize-value v BETA-NORMALIZE-CAP)])
               (hash-set! global-env name v*)
               (when complete? (index-declaration! name v*))
               v*)))]
        [(abstraction? e)
         (let ([arg (abstraction-arg e)]
               [body (abstraction-body e)]
               [cb (compile-e (abstraction-body e) (cons (abstraction-arg e) scope))])
           (lambda (env)
             (closure arg body env cb scope)))]
        [(application? e)
         (let ([ce1 (compile-e (application-e1 e) scope)]
               [ce2 (compile-e (application-e2 e) scope)])
           (lambda (env)
             (let ([v1 (ce1 env)]
                   [v2 (ce2 env)])
               (if (closure? v1)
                   ((closure-compiled-body v1) (cons v2 (closure-env v1)))
                   (error "Can't call application with non-closure")))))]
        [(variable? e)
         (let* ([name (variable-name e)]
                [idx (index-of scope name)])
           (if idx
               (lambda (env) (list-ref env idx))
               (lambda (env)
                 (hash-ref global-env name
                           (lambda () (error "Variable not found in the current environment: " name))))))]
        [(closure? e) (lambda (env) e)]
        [(inspection? e)
         (let ([ce (compile-e (inspection-e e) scope)])
           (lambda (env)
             (let* ([res (ce env)]
                    [name (lambda-recognize res)])
               (println (if name
                            (string-append (lambda->string res) "  ~ " name)
                            (lambda->string res)))
               res)))]
        [#t (error "The given expression is not part of the lambda language definition")]))

(define (eval-under-env e env)
  ((compile-e e) env))

(define (lambda-eval e)
  (eval-under-env e null))

(define (lambda-execute stmts)
  (let ([compiled-stmts (map compile-e stmts)])
    (map (lambda (c) (c null)) compiled-stmts)))

; --- Symbol recognition heuristic -------------------------------------------
;
; Whether two lambda terms always behave the same is undecidable in general,
; so this doesn't try to prove full equivalence -- it beta-reduces both sides
; (bounded by a step cap, since normalization itself isn't guaranteed to
; terminate) and compares alpha-equivalence along the way. That catches
; results built out of already-named pieces even when they haven't been
; literally reduced to that piece's shape yet, e.g. `PLUS TWO THREE` matching
; `FIVE` once both sides are expanded to the same flat numeral form, not just
; the narrower case where the two ASTs already coincide without reduction.

(define (substitute e subst)
  (cond [(variable? e)
         (hash-ref subst (variable-name e) e)]
        [(abstraction? e)
         (let ([arg (abstraction-arg e)])
           (abstraction arg (substitute (abstraction-body e) (hash-remove subst arg))))]
        [(application? e)
         (application (substitute (application-e1 e) subst)
                      (substitute (application-e2 e) subst))]
        [else e]))

(define (quote-value v)
  (if (closure? v)
      (let* ([names (closure-env-names v)]
             [vals (map quote-value (closure-env v))]
             [subst (make-immutable-hash (map cons names vals))])
        (abstraction (closure-arg v) (substitute (closure-body v) subst)))
      v))

(define (alpha-normalize e [depth 0] [renames (hash)])
  (cond [(variable? e)
         (variable (hash-ref renames (variable-name e) (variable-name e)))]
        [(abstraction? e)
         (let* ([fresh (string-append "_" (number->string depth))]
                [renames* (hash-set renames (abstraction-arg e) fresh)])
           (abstraction fresh (alpha-normalize (abstraction-body e) (add1 depth) renames*)))]
        [(application? e)
         (application (alpha-normalize (application-e1 e) depth renames)
                      (alpha-normalize (application-e2 e) depth renames))]
        [else e]))

(define (alpha-equal? a b)
  (equal? (alpha-normalize a) (alpha-normalize b)))

; --- Bounded beta-normalization ----------------------------------------------
;
; Leftmost-outermost (normal order) reduction with capture-avoiding
; substitution. Reduction to normal form is undecidable in general (e.g. a
; bare, unapplied Y/Z combinator has no normal form at all), so every caller
; passes a step cap and is expected to fall back to the un-reduced term when
; the cap is hit rather than trust a truncated intermediate result.

(define fresh-counter (box 0))
(define (fresh-name base)
  (set-box! fresh-counter (add1 (unbox fresh-counter)))
  (string-append base "%" (number->string (unbox fresh-counter))))

(define (free-vars e)
  (cond [(variable? e) (list (variable-name e))]
        [(abstraction? e) (remove* (list (abstraction-arg e)) (free-vars (abstraction-body e)))]
        [(application? e) (append (free-vars (application-e1 e)) (free-vars (application-e2 e)))]
        [else '()]))

; substitutes `val` for free occurrences of `arg` in `body`, renaming bound
; variables in `body` that would otherwise capture a free variable of `val`.
(define (subst1 body arg val)
  (cond [(variable? body)
         (if (equal? (variable-name body) arg) val body)]
        [(application? body)
         (application (subst1 (application-e1 body) arg val)
                      (subst1 (application-e2 body) arg val))]
        [(abstraction? body)
         (let ([bound (abstraction-arg body)])
           (cond [(equal? bound arg) body]
                 [(member bound (free-vars val))
                  (let* ([fresh (fresh-name bound)]
                         [renamed-body (subst1 (abstraction-body body) bound (variable fresh))])
                    (abstraction fresh (subst1 renamed-body arg val)))]
                 [else (abstraction bound (subst1 (abstraction-body body) arg val))]))]
        [else body]))

; single leftmost-outermost reduction step; second value reports whether a
; redex was found and contracted.
(define (beta-reduce-step e)
  (cond [(application? e)
         (let ([e1 (application-e1 e)] [e2 (application-e2 e)])
           (if (abstraction? e1)
               (values (subst1 (abstraction-body e1) (abstraction-arg e1) e2) #t)
               (let-values ([(e1* c1?) (beta-reduce-step e1)])
                 (if c1?
                     (values (application e1* e2) #t)
                     (let-values ([(e2* c2?) (beta-reduce-step e2)])
                       (if c2?
                           (values (application e1 e2*) #t)
                           (values e #f)))))))]
        [(abstraction? e)
         (let-values ([(b* c?) (beta-reduce-step (abstraction-body e))])
           (if c? (values (abstraction (abstraction-arg e) b*) #t) (values e #f)))]
        [else (values e #f)]))

; self-application combinators (Y/Z, or anything defined recursively) grow the
; term by roughly a full copy of themselves on every step instead of shrinking
; toward a normal form, so a step cap alone still leaves O(cap) work *per
; step*. Bailing once a term outgrows this bound turns that into a cheap,
; fast failure instead of a slow one.
(define MAX-TERM-SIZE 4000)
(define (term-size e)
  (cond [(application? e) (+ 1 (term-size (application-e1 e)) (term-size (application-e2 e)))]
        [(abstraction? e) (+ 1 (term-size (abstraction-body e)))]
        [else 1]))

; reduces `e` to normal form, up to `cap` steps. Third value is #f when the
; cap (or the size bound) was hit before reaching normal form (result is a
; partial reduction, not safe to treat as canonical).
(define (beta-normalize e cap)
  (let loop ([e e] [n 0])
    (cond [(>= n cap) (values e n #f)]
          [(> (term-size e) MAX-TERM-SIZE) (values e n #f)]
          [else
           (let-values ([(e* changed?) (beta-reduce-step e)])
             (if changed? (loop e* (add1 n)) (values e n #t)))])))

; steps both sides forward each round instead of lockstepping to a fixed
; depth first -- two semantically equal terms can need a different number of
; steps to reach normal form, so comparing only after each is independently
; (and possibly asymmetrically) fully normalized would risk never lining the
; two up. Comparing every round, and stopping the moment neither side can
; step further, avoids that without requiring the two paces to match.
(define (terms-equivalent? a b cap)
  (let loop ([a a] [b b] [n 0])
    (cond [(alpha-equal? a b) #t]
          [(>= n cap) #f]
          [(or (> (term-size a) MAX-TERM-SIZE) (> (term-size b) MAX-TERM-SIZE)) #f]
          [else
           (let*-values ([(a* ca?) (beta-reduce-step a)]
                         [(b* cb?) (beta-reduce-step b)])
             (if (or ca? cb?)
                 (loop a* b* (add1 n))
                 #f))])))

(define BETA-NORMALIZE-CAP 2000)

; reduction already spent on a term is kept on the term, not redone the next
; time it's inspected. Keyed on the closure's identity (eq?) rather than its
; contents, since two calls with the very same runtime value are the case
; that matters (e.g. one query compared against every global, or the same
; value inspected across several `?`s); a weak hash lets dead values drop out
; instead of pinning them in memory. Partial (cap-hit) reductions are cached
; too -- as a resume point, not a claim of being canonical -- so a second
; attempt with a larger budget would pick up where the first left off rather
; than starting over from the raw term.
(define normalize-cache (make-weak-hasheq))

; returns (values reduced-body complete?) for closure v's body, reusing any
; prior reduction recorded for v instead of re-deriving it from scratch.
(define (normalized-body v cap)
  (cond [(hash-ref normalize-cache v #f)
         => (lambda (cached) (values (car cached) (cdr cached)))]
        [else
         (let ([term (quote-value v)])
           (let-values ([(body* n complete?) (beta-normalize (abstraction-body term) cap)])
             (hash-set! normalize-cache v (cons body* complete?))
             (values body* complete?)))]))

; a value's normal form, if it fully reduces within the cap, becomes the
; value on record for its name -- so later declarations/comparisons see the
; canonical shape (e.g. `A = PLUS TWO THREE;` gets stored looking like
; `FIVE`) instead of re-deriving it every time. Left as-is when the cap is
; hit, since a partial reduction isn't a safe replacement for the original.
; second value reports whether normalization completed.
(define (normalize-value v cap)
  (if (closure? v)
      (let-values ([(body* complete?) (normalized-body v cap)])
        (if complete?
            (values (let ([arg (closure-arg v)])
                      (closure arg body* '() (compile-e body* (list arg)) '()))
                    #t)
            (values v #f)))
      (values v #f)))

; --- Canonical-form index ----------------------------------------------------
;
; lambda-recognize used to be a linear scan: re-normalize and pairwise-compare
; against every global, on every `?`. Most of that work is wasted -- a
; numeral target has no chance of matching PLUS or Z, but the scan still pays
; for a full comparison against them. Declared symbols that fully normalize
; are indexed by their canonical (alpha-normal) form as they're declared, so
; a target that also fully normalizes resolves in one hash lookup instead of
; a pass over every name. The linear scan remains as a fallback for targets
; or symbols that don't reach a normal form within the cap (e.g. Z itself).
(define canonical-index (make-hash))   ; canonical form -> name
(define name->canonical (make-hash))   ; name -> canonical form, to invalidate on rebind

(define (canonicalize-closure v)
  (alpha-normalize (abstraction (closure-arg v) (closure-body v))))

(define (index-declaration! name v)
  (when (hash-has-key? name->canonical name)
    (let ([old-canon (hash-ref name->canonical name)])
      (when (equal? (hash-ref canonical-index old-canon #f) name)
        (hash-remove! canonical-index old-canon))))
  (let ([canon (canonicalize-closure v)])
    (hash-set! canonical-index canon name)
    (hash-set! name->canonical name canon)))

(define (lambda-recognize v)
  (let-values ([(target complete?) (normalized-body v BETA-NORMALIZE-CAP)])
    (or (and complete?
             (hash-ref canonical-index
                        (alpha-normalize (abstraction (closure-arg v) target))
                        #f))
        (for/first ([(name val) (in-hash global-env)]
                    #:when (let-values ([(candidate __) (normalized-body val BETA-NORMALIZE-CAP)])
                             (terms-equivalent? target candidate BETA-NORMALIZE-CAP)))
          name))))
