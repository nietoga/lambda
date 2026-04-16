#lang racket

(provide (all-defined-out))

(require parser-tools/lex
         (prefix-in : parser-tools/lex-sre))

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
