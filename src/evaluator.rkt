#lang racket

(provide (all-defined-out))

(require "ast.rkt" "utils.rkt")

(define global-env (make-hash))

(define (lambda-clear)
  (hash-clear! global-env))

; scope tracks the lexically enclosing abstraction args (innermost first) so
; that variable references are resolved to a stack index (or a global lookup)
; once, at compile time, instead of walking a name-keyed chain on every access.
(define (compile-e e [scope null])
  (cond [(binding? e)
         (let ([name (binding-name e)]
               [ce (compile-e (binding-e e) null)])
           (lambda (env)
             (let ([v (ce env)])
               (hash-set! global-env name v)
               v)))]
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
; so this doesn't try to prove equivalence. Instead it reads a runtime value
; back into a closed term: each closure's free variables are substituted with
; the quoted form of whatever they're actually bound to (exactly what
; closure-env/env-names record), and bound variables are renamed canonically
; so alpha-equivalent terms compare equal. A value is "recognized" as a
; declared symbol when its reified term is literally identical to the
; symbol's. That catches the common case -- a result built (via call-by-value
; reduction) out of already-named pieces, like `OR FALSE TRUE` coming back
; out looking exactly like TRUE -- without claiming to catch every
; semantically-equal-but-differently-shaped term (e.g. one that still needs
; beta/eta reasoning under a binder to prove equal).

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

(define (canonical-form v)
  (alpha-normalize (quote-value v)))

(define (lambda-recognize v)
  (for/first ([(name val) (in-hash global-env)]
              #:when (equal? (canonical-form val) (canonical-form v)))
    name))
