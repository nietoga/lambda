#lang racket

(provide (all-defined-out))

(struct binding (name e) #:transparent)
(struct abstraction (arg body) #:transparent)
(struct application (e1 e2) #:transparent)
(struct variable (name) #:transparent)
(struct closure (arg body env compiled-body) #:transparent)
(struct inspection (e) #:transparent)
