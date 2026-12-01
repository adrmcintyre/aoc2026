;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Input parsing

; return list of objects read from input
(define (read-input filename)
    (call-with-input-file filename
        (lambda (file)
            (let loop ((items '()))
                (let ((item (read file)))
                    (if (eof-object? item) (reverse items)
                        (loop (cons item items))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Histogram

; initialises a histogram for n items
(define (make-histo n)
    (make-vector n 0))

; updates the histogram, counting an occurrence of x
(define (histo-insert! x)
    (vector-set! *histo* x (+ (vector-ref *histo* x) 1)))

; returns the length of the histogram
(define histo-len vector-length)

; returns count of nth bucket
(define histo-ref vector-ref)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Buckets

; returns a bucket containing index and count
(define bucket cons)

; returns the index part of a bucket
(define bucket-index car)

; returns the count part of a bucket
(define bucket-count cdr)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Solution

(define *input* (read-input "input"))

(define *histo* (make-histo (+ 1 (apply max *input*))))

(for-each histo-insert! *input*)

(define *histo-len* (histo-len *histo*))

(define (solution b1 b2 b3)
      (* (bucket-index b1) (bucket-index b2) (bucket-index b3)))

(let loop ((i 0)
           (b1 (bucket 0 0))
           (b2 (bucket 0 0))
           (b3 (bucket 0 0)))
    (if (>= i *histo-len*) (solution b1 b2 b3)
        (let ((c (histo-ref *histo* i)) (next (+ i 1)))
            (cond
                ((> c (bucket-count b1)) (loop next (bucket i c) b1 b2))
                ((> c (bucket-count b2)) (loop next b1 (bucket i c) b2))
                ((> c (bucket-count b3)) (loop next b1 b2 (bucket i c)))
                (else (loop next b1 b2 b3))))))
