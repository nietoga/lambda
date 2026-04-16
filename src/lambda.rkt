#lang racket

(provide (all-defined-out))

(require parser-tools/yacc
         parser-tools/lex
         (prefix-in : parser-tools/lex-sre))

(struct binding (name e) #:transparent)

(struct abstraction (arg body) #:transparent)
(struct application (e1 e2) #:transparent)
(struct variable (name) #:transparent)

(struct closure (arg body env compiled-body) #:transparent)
(struct inspection (e) #:transparent)

(define-tokens lambda-tokens (ID))
(define-empty-tokens lambda-empty-tokens (\\ \. \( \) = \; \? EOF))
(define-lex-abbrevs (digit (char-range #\0 #\9)))

(define lambda-lexer
  (lexer
   [(eof) 'EOF]
   [(:or #\tab #\space #\newline)
    (lambda-lexer input-port)]
   [(:or "\\" "." "(" ")" "=" ";" "?")
    (string->symbol lexeme)]
   [(:: (:or #\_ (:: alphabetic))
        (:* (:or #\_ (:: alphabetic) (:: digit))))
    (token-ID lexeme)]))

(define lambda-parser
  (parser
   (start statement-list)
   (end EOF)
   (tokens lambda-tokens lambda-empty-tokens)
   (error (lambda (ok? name value)
            (error "Parsing failed")))
   (grammar
    (statement-list
     [(statement \; statement-list) (cons $1 $3)]
     [() null])
    (statement
     [(ID = abstraction) (binding $1 $3)]
     [(\? abstraction) (inspection $2)])
    (abstraction
     [(\\ ID \. abstraction) (abstraction $2 $4)]
     [(application) $1])
    (application
     [(application atomic) (application $1 $2)]
     [(atomic) $1])
    (atomic
     [(ID) (variable $1)]
     [(\( abstraction \)) $2]))))

(define (program->lambda program)
  (let* ([port (open-input-string program)]
         [lexer (lambda () (lambda-lexer port))])
    (lambda-parser lexer)))

(define (string->lambda s)
  (let ([xs (program->lambda s)])
    (if (= (length xs) 1)
        (car xs)
        (error "Only 1 expression was expected in string"))))

(define (lambda->string e)
  (cond [(binding? e)
         (let ([name (binding-name e)]
               [e (binding-e e)])
           (string-append name "=" (lambda->string e) ";"))]
        [(abstraction? e)
         (let ([arg (abstraction-arg e)]
               [body (abstraction-body e)])
           (string-append "(" "\\" arg "." (lambda->string body) ")"))]
        [(application? e)
         (let ([e1 (application-e1 e)]
               [e2 (application-e2 e)])
           (string-append
            "(" (lambda->string e1) " " (lambda->string e2) ")"))]
        [(variable? e)
         (variable-name e)]
        [(closure? e)
         (let ([arg (closure-arg e)]
               [body (closure-body e)])
           (string-append "(" "\\" arg "." (lambda->string body) ")"))]
        [(inspection? e)
         (let ([e (inspection-e e)])
           (string-append "?" (lambda->string e)))]
        [#t (error "The given expression is not part of the lambda language definition")]))

(define (lambda->program program)
  (foldr string-append "" (map lambda->string program)))

(define global-env null)

(define (lookup-variable name env)
  (if (null? env)
      (error "Variable not found in the current environment: " name)
      (if (equal? name (caar env))
          (cdar env)
          (lookup-variable name (cdr env)))))

(define (compile-e e)
  (cond [(binding? e)
         (let ([name (binding-name e)]
               [ce (compile-e (binding-e e))])
           (lambda (env)
             (let ([v (ce env)])
               (set! global-env (cons (cons name v) global-env))
               v)))]
        [(abstraction? e)
         (let ([arg (abstraction-arg e)]
               [body (abstraction-body e)]
               [cb (compile-e (abstraction-body e))])
           (lambda (env)
             (closure arg body env cb)))]
        [(application? e)
         (let ([ce1 (compile-e (application-e1 e))]
               [ce2 (compile-e (application-e2 e))])
           (lambda (env)
             (let ([v1 (ce1 env)]
                   [v2 (ce2 env)])
               (if (closure? v1)
                   ((closure-compiled-body v1) (cons (cons (closure-arg v1) v2) (closure-env v1)))
                   (error "Can't call application with non-closure")))))]
        [(variable? e)
         (let ([name (variable-name e)])
           (lambda (env)
             (lookup-variable name env)))]
        [(closure? e) (lambda (env) e)]
        [(inspection? e)
         (let ([ce (compile-e (inspection-e e))])
           (lambda (env)
             (let ([res (ce env)])
               (println (lambda->string res))
               res)))]
        [#t (error "The given expression is not part of the lambda language definition")]))

(define (eval-under-env e env)
  ((compile-e e) env))

(define (lambda-clear)
  (set! global-env null))

(define (lambda-eval e)
  (eval-under-env e global-env))

(define (lambda-execute stmts)
  (let ([compiled-stmts (map compile-e stmts)])
    (map (lambda (c) (c global-env)) compiled-stmts)))
