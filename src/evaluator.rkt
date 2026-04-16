#lang racket

(provide (all-defined-out))

(require "ast.rkt" "utils.rkt")

(define global-env null)

(define (lambda-clear)
  (set! global-env null))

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

(define (lambda-eval e)
  (eval-under-env e global-env))

(define (lambda-execute stmts)
  (let ([compiled-stmts (map compile-e stmts)])
    (map (lambda (c) (c global-env)) compiled-stmts)))
