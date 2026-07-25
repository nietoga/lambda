#lang racket

(provide (all-defined-out))

(struct binding (name e) #:transparent)
(struct abstraction (arg body) #:transparent)
(struct application (e1 e2) #:transparent)
(struct variable (name) #:transparent)
; env-names parallels env: the name each captured value was bound to in the
; enclosing scope, at the position it occupies in env. It lets us read a
; closure's free variables back into a substituted term (see evaluator.rkt's
; quote-value) purely from the closure itself, with no extra bookkeeping.
(struct closure (arg body env compiled-body env-names) #:transparent)
(struct inspection (e) #:transparent)
