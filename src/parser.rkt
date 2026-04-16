#lang racket

(provide (all-defined-out))

(require parser-tools/yacc
         "lexer.rkt"
         "ast.rkt")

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
