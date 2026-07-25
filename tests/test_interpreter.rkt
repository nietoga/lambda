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

(test-case "Symbol recognition: reduction result matches an existing symbol"
  (lambda-clear)
  (let* ([program "TRUE = \\x.\\y. x; FALSE = \\x.\\y. y; IF = \\x. x; OR = \\x.\\y. IF x TRUE y; ? OR FALSE TRUE;"]
         [stmts (program->lambda program)]
         [results (lambda-execute stmts)])
    (check-equal? (lambda-recognize (last results)) "TRUE")))

(test-case "Symbol recognition: alpha-equivalent symbols recognize each other"
  (lambda-clear)
  (let* ([program "TRUE = \\x.\\y. x; K = \\a.\\b. a;"]
         [stmts (program->lambda program)])
    (lambda-execute stmts)
    ; hash iteration order is unspecified, so either name is an acceptable
    ; witness -- what matters is that a match was found at all.
    (check-not-false (member (lambda-recognize (hash-ref global-env "K")) (list "TRUE" "K")))))

(test-case "Symbol recognition: no match returns false"
  (lambda-clear)
  (let* ([program "TRUE = \\x.\\y. x; ? \\x. x x;"]
         [stmts (program->lambda program)]
         [results (lambda-execute stmts)])
    (check-false (lambda-recognize (last results)))))
