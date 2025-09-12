#lang scheme

;__________________ DEFINICIONES______________________

(define (book-find booklst id)
  (if (filter (lambda (x) (= id (car x))) booklst)
      #t
      #f))

(provide book-find)