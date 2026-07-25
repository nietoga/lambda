#! /usr/bin/env racket

#lang racket

(require "lambda.rkt")

(define (run-file path)
  (lambda-execute (program->lambda (file->string path))))

(define args (current-command-line-arguments))

(if (= (vector-length args) 1)
    (void (run-file (vector-ref args 0)))
    (begin
      (displayln "Usage: run.rkt <file.lmd>" (current-error-port))
      (exit 1)))
