#lang racket

(require rackunit
         "../src/lambda.rkt")

(test-case "Identity function"
  (lambda-clear)
  (let* ([program "ID = \\x. x; ? ID;"]
         [stmts (program->lambda program)]
         [results (lambda-execute stmts)])
    (check-equal? (lambda->string (last results)) "(\\x.x)")))

(test-case "Church Booleans"
  (lambda-clear)
  (let* ([program "TRUE = \\x.\\y. x; FALSE = \\x.\\y. y; IF = \\p. p; ? IF TRUE FALSE TRUE;"]
         [stmts (program->lambda program)]
         [results (lambda-execute stmts)])
    (check-equal? (lambda->string (last results)) "(\\x.(\\y.y))")))

(test-case "SKI Combinators"
  (lambda-clear)
  (let* ([program "I = \\x. x; K = \\x.\\y. x; S = \\x.\\y.\\z. x z (y z); ? S K K I;"]
         [stmts (program->lambda program)]
         [results (lambda-execute stmts)])
    (check-equal? (lambda->string (last results)) "(\\x.x)")))

(test-case "Nested Applications"
  (lambda-clear)
  (let* ([program "ID = \\x. x; NESTED = (\\x.\\y. x y) (\\z. z) (\\a. a); ? NESTED;"]
         [stmts (program->lambda program)]
         [results (lambda-execute stmts)])
    (check-equal? (lambda->string (last results)) "(\\a.a)")))
