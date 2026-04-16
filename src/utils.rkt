#lang racket

(provide (all-defined-out))

(require "ast.rkt")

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
