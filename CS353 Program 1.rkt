#lang racket
;written by ChatGPT 5.2 checks if a given input is a file
(define (file? disk-member)
  (and (list? disk-member)
       (= (length disk-member) 2)
       (symbol? (first disk-member))
       (number? (second disk-member))))
;Written by me, checks if member of disk is a folder
(define (folder? disk-member)
  (and (list? disk-member)
       (symbol? (first disk-member))
       (not (file? disk-member))))
;written by ChatGPT 5.2 uses tail recursion to count files in disk
;changed parameter name for helper function
(define (count-files disk-map)
  (cond
    [(not (valid-disk? disk-map))
     (display "Invalid disk")
     (newline)]
    [else
     (define (count-files-helper node acc)
       (cond
         [(file? node) (+ acc 1)]
         [else
          (foldl count-files-helper acc (rest node))]))
     (count-files-helper disk-map 0)]))
;logic improved by ChatGPT 5.2
(define (find-file filename disk-map)
  (cond
    [(not (valid-disk? disk-map))
     (display "Invalid disk")
     (newline)]
    [else
     (cond
       [(file? disk-map)
        (equal? filename (first disk-map))]
       [(list? disk-map)
        (ormap (lambda (item)
                 (find-file filename item))
               (rest disk-map))]
       [else #f])]))
;written by ChatGPT 5.2, moved into separate function by me
;determines the cost for a single file
(define (determine-cost disk-map depth is-compressed?)
       (let* ([size (second disk-map)]
            [adjusted-size (if is-compressed?
                               (/ size 2)
                               size)]
            [latency (* 10 depth)])
       (+ adjusted-size latency)))
;written by ChatGPT 5.2, moved into separate function by me
;toggles compression if folder starts with @
(define (determine-compression folder-name is-compressed?)
  (cond
    [(and (symbol? folder-name)
          (char=? (string-ref (symbol->string folder-name) 0)
                  #\@))
     (not is-compressed?)]
    [else
     is-compressed?]))

(define (total-cost disk-map depth is-compressed?)
  (cond
    [(not (valid-disk? disk-map))
     (display "Invalid disk")
     (newline)]
    [else
     (cond
       ; First case: File
       [(file? disk-map)
        (determine-cost disk-map depth is-compressed?)]
       ; Second case: Folder
       [else
        (let* ([folder-name (first disk-map)]
               [contents (rest disk-map)]
               [new-compressed?
                (determine-compression folder-name is-compressed?)])
          (apply + (map (lambda (car)
                          (total-cost car
                                      (if (folder? car)
                                          (add1 depth)
                                          depth)
                                      new-compressed?))
                        contents)))])]))
;Written by ChatGPT 5.2, refined by me
(define (list-heavy-files disk-map threshold)
  (cond
    [(not (valid-disk? disk-map))
     (display "Invalid disk")
     (newline)]
    [else  
     ;; Public wrapper: start at depth 0, compression off
     (define (helper node depth is-compressed?)
       (cond
         ;; -------------------------
         ;; File case
         ;; -------------------------
         [(file? node)
          (let* ([cost (determine-cost node depth is-compressed?)]
                 [name (first node)])
            (if (> cost threshold)
                (list name) ; include file name
                '()))]       ; else empty list

         ;; -------------------------
         ;; Folder case
         ;; -------------------------
         [else
          (let* ([folder-name (first node)]
                 [contents (rest node)]
                 [new-compressed?
                  (determine-compression folder-name is-compressed?)])
            ;; recurse on all children and flatten results
            ;Fixed to use foldr so the list is in depth-increasing order
            (foldr append '()
                   (map (lambda (child)
                          (helper child
                                  (if (folder? child)
                                      (add1 depth)
                                      depth) ; increase depth for children
                                  new-compressed?))
                        contents)))]))
     ;; initial call
     (helper disk-map 0 #f)]))
;written by ChatGPT 5.2
;displays the disk with 2 spaces of indentation per level of depth
;manually fixed depth logic
(define (display-tree disk-map depth)
  (cond
    [(not (valid-disk? disk-map))
     (display "Invalid disk")
     (newline)]
    [else
     (cond
       [(file? disk-map)
        (let ([name (first disk-map)]
              [size (second disk-map)])
          (display (make-string (* 2 depth)))
          (display name)
          (display " ")
          (display size)
          (newline))]
       [else
        (let* ([folder-name (first disk-map)]
               [contents (rest disk-map)])
          (display (make-string (* 2 depth)))
          (display folder-name)
          (newline)
          (for-each (lambda (child)
                      (display-tree child
                                    (if (folder? child)
                                        (add1 depth)
                                        depth)))
                    contents))])]))
;written by ChatGPT 5.2, checks if given disk is valid
(define (valid-disk? disk-map)
  ;first check if the disk-map is not a list or is empty
  (cond
    [(or (not (list? disk-map))
         (empty? disk-map))
     #f]
    ;check if the first element in the list is a symbol or string
    [else
     (let ([name (first disk-map)]
           [contents (rest disk-map)])
       (if (not (or (symbol? name)
                    (string? name)))
           #f
           ;if first element is valid, check if it is a file
           ;(length of 2 where the second element is a number)
           (cond
             [(and (= (length disk-map) 2)
                   (number? (second disk-map)))
              #t]
             ;recursively check the rest of the list if not a file
             [else
              (andmap valid-disk? contents)])))]))