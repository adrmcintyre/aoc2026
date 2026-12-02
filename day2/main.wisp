(define *input-file* "input")


; define a color as in index into the repeating sequence of waypoints

; roygbv
; 012345

(define *seq-length* 6)

(define (char->waypoint ch)
    (case ch
        ((#\r) 0)
        ((#\o) 1)
        ((#\y) 2)
        ((#\g) 3)
        ((#\b) 4)
        ((#\v) 5)
        (else #f)))

; convert stream of colours into a list of ops
(define (read-input filename)
    (call-with-input-file filename
        (lambda (file)
            (let loop ((waypoints '()))
                (let ((waypoint (char->waypoint (read-char file))))
                    (if waypoint (loop (cons waypoint waypoints))
                        (reverse waypoints)))))))

(define *program* (read-input *input-file*))

; convert an absolute position in the repeating
; sequence into the corrsponding waypoint
(define (position->waypoint pos)
    (modulo pos *seq-length*))

(let loop ((seq-pos 0) (prog *program*))
    (if (null? prog) seq-pos
        (let ((cur-waypoint (position->waypoint seq-pos))
              (next-waypoint (first prog))
              (rest-prog (rest prog)))
            (if (= cur-waypoint next-waypoint)
                (loop (+ seq-pos *seq-length*) rest-prog)
                (loop (+ (- seq-pos cur-waypoint) next-waypoint) rest-prog)))))
        
