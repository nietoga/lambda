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
             (closure arg body env cb)))]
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
             (let ([res (ce env)])
               (println (lambda->string res))
               res)))]
        [#t (error "The given expression is not part of the lambda language definition")]))

(define (eval-under-env e env)
  ((compile-e e) env))

(define (lambda-eval e)
  (eval-under-env e null))

(define (lambda-execute stmts)
  (let ([compiled-stmts (map compile-e stmts)])
    (map (lambda (c) (c null)) compiled-stmts)))
