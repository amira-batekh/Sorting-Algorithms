;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-advanced-reader.ss" "lang")((modname Project_FinalMaybe) (read-case-sensitive #t) (teachpacks ((lib "image.rkt" "teachpack" "2htdp") (lib "universe.rkt" "teachpack" "2htdp"))) (htdp-settings #(#t constructor repeating-decimal #t #t none #f ((lib "image.rkt" "teachpack" "2htdp") (lib "universe.rkt" "teachpack" "2htdp")) #f)))
(require while)
#| Github code using heap-sort |#

;--------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------

#|



A heap is either:
  1. empty
  2. (list number heap heap), where the number is
     greater than the roots, if any, of the two subheaps

Template for functions on a heap

;; Sample heaps
(define HEAP0 '())
(define HEAP1 ...)
     ...
  
;; heap ... --> ...
;; Purpose:
(define (f-on-heap a-heap ...)
  (if (empty? a-heap)
      ...
      ...(first a-heap)...
         (f-on-heap (second a-heap)...
         (f-on-heap (third a-heap)...))

;; Sample expressions for f-on-heap
(define HEAP0-VAL ...)
(define HEAP1-VAL ...)
     ...

;; Tests using sample computations for f-on-heap
(check-expect (f-on-heap HEAP0 ...) HEAP0-VAL)
(check-expect (f-on-heap HEAP1 ...) HEAP1-VAL)
     ...

;; Tests using sample values for f-on-heap
(check-expect (f-on-heap ... ...) ...)
     ...

|#

;; sample values for vectors 
(define V0 (vector))
(define V1 (vector 10 3 7 17 11))
(define V2 (vector 31 46 60 22 74 22 27 60 20 44 23 85 86 67 12 75 80 77 62 37))
(define V5 (vector 13 11 14 47 35))
(define V6 (vector 6 7 8 9 10 11 12 13 14 15))
(define V7 (vector 98 -53 56 -85 -79 -18 57 -58 -61 2))
(define V8 (vector 28 -1 78 -85 39 4 -43 50 -99 9))
(define V9 (vector 9 10 11 12 13 14 15 16 17 18))
(define V10 (vector 36 -81 -46 -33 -60 63 -80 12 -36 38))
(define V11 (vector 11 12 13 14 15 16 17 18 19 20))
(define V12 (vector 3 -98 -49 -74 -40 -97 -79 -44 -46 83))
(define V13 (vector 13 14 15 16 17 18 19 20 21 22))
(define V14 (vector -48 -20 23 -35 5 -26 73 1 59 -73))
(define V15 (vector 15 16 17 18 19 20 21 22 23 24))
(define V16 (vector 97 -63 63 -21 26 -94 98 -45 13 -84))
(define V17 (vector 17 18 19 20 21 22 23 24 25 26))
(define V18 (vector -96 93 36 -7 -30 -92 58 -62 -21 36))
(define V19 (vector 19 20 21 22 23 24 25 26 27 28))
(define V20 (vector 46 2 42 31 9 60 -61 2 60 58))
(define V21 (vector 21 22 23 24 25 26 27 28 29 30))
(define V22 (vector 60 90 -61 2 58 -31 10 22 60 -3))
(define V23 (vector 17 -41 -82 -51 70 -89 -96 -85 70 33))
(define V24 (vector 24 25 26 27 28 29 30 31 32 33))
(define V25 (vector 27 15 31 45 34 55 30 50 93 74))
(define V26 (vector 53 -49 50 74 93 24 -49 19 -96 -89))
(define V27 (vector 27 28 29 30 31 32 33 34 35 36))
(define V28 (vector 23 -81 -58 -99 78 -30 46 -66 -32 -7))
(define V29 (vector 52 3 -78 -78 -49 48 -68 -87 -27 -84))

;; Sample values using build vector
(define V3 (build-vector 10 (λ (i) i)))
(define V4 (build-vector 10 (λ (i) (sub1 (- 10 i)))))
(define V30 (build-vector 10 (λ (i) (* 2 i))))                 
(define V31 (build-vector 10 (λ (i) (- 9 i))))                  
(define V32 (build-vector 10 (λ (i) (+ 5 i))))                  
(define V33 (build-vector 10 (λ (i) (- i 5))))                  
(define V34 (build-vector 10 (λ (i) (modulo (* i i) 20))))      
(define V35 (build-vector 10 (λ (i) (random 100))))             
(define V36 (build-vector 10 (λ (i) (if (even? i) i (- i)))))   
(define V37 (build-vector 10 (λ (i) (* i -1))))                 
(define V38 (build-vector 10 (λ (i) (add1 (* 3 i)))))          
(define V39 (build-vector 10 (λ (i) (quotient i 2))))          


;;------------------------------------------------
;; Heap Sort (Recursive)
;;------------------------------------------------

;; (vectorof number) --> (void)
;; Purpose: Sort the given vector in nondecreasing order
;; Effect: The given vector's elements are rearranged in nondecreasing order
(define (heap-sort-in-place! V)
  (local [;; natnum natnum --> (void)
          ;; Purpose: Swap the elements at the given indices
          ;; Effect: V is mutated by swapping elements at given indices
          (define (swap! i j)
            (local [(define temp (vector-ref V i))]
              (begin
                (vector-set! V i (vector-ref V j))
                (vector-set! V j temp))))

          ;; natnum --> natnum
          ;; Purpose: Return the index for the right subheap's root
          (define (right-heap-root parent-index)
            (+ (* 2 parent-index) 2))
                    
          ;; natnum --> natnum
          ;; Purpose: Return the index for the left subheap's root
          (define (left-heap-root parent-index)
            (add1 (* 2 parent-index)))

          ;; natnum --> natnum
          ;; Purpose: Return the parent index in the heap
          ;; Assumption: the given index is in [0..(sub1 (vector-length V))]
          (define (parent i)
            (if (even? i)
                (quotient (sub1 i) 2)
                (quotient i 2)))

          ;; heapify!: [int int] --> (void)
          ;; Purpose: For the given VINTV, make the given vector a heap
          ;; Effect: Reorganizes the vector elements to form a heap rooted at low
          ;; Assumption: The given VINTV is valid for V and low > 0
          (define (heapify! low high)
            (cond [(> low high) (void)]
                  [else
                   (local [(define parent-index (parent high))]
                     (cond [(>= (vector-ref V parent-index) (vector-ref V high))
                            (heapify! low (sub1 high))]
                           [else (begin
                                   (swap! parent-index high)
                                   (trickle-down! high (sub1 (vector-length V)))
                                   (heapify! low (sub1 high)))]))]))
         
                        
                        
                               
                        

          ;; trickle-down!: [int int] --> (void)
          ;; Purpose: For the given VINTV, re-establish a heap rooted at low
          ;; Effect: Vector elements are rearranged to have a heap rooted at low
          ;; Assumption: V[low+1..high] are all heap roots
          (define (trickle-down! low high)
            (local [(define rc-index (right-heap-root low))
                    (define lc-index (left-heap-root low))]
              (cond [(> lc-index high) (void)] ;; root has no children
                    [(> rc-index high)         ;; root only has a left child
                     (if (<= (vector-ref V lc-index) (vector-ref V low))
                         (void)
                         (begin
                           (swap! low lc-index)
                           (trickle-down! lc-index high)))]
                    [else ;; root has two children
                     (local [(define mc-index (if (>= (vector-ref V lc-index)
                                                      (vector-ref V rc-index))
                                                  lc-index
                                                  rc-index))]
                       (cond [(>= (vector-ref V low) (vector-ref V mc-index))
                              (void)]
                             [else (begin
                                     (swap! low mc-index)
                                     (trickle-down! mc-index high))]))])))
          
          ;; Termination argument
          ;; A recursive call is only made when V[low] has 1 or 2 children.
          ;; That is, the index of any child must be less than or equal to
          ;; high. Every recursive call is made with an interval formed by
          ;; a child index and high. Eventually, the given vector interval
          ;; becomes empty or V[low} is a heap root and the mutator terminates.
    
          ;; [int int] --> (void)
          ;; Purpose: For the given VINTV, sort the vector elements
          ;; Effect: V's elements in the VINTV are rearranged in non-decreasing order
          ;; Assumption: V is a heap and given VINTV is valid for V
          (define (sorter! low high)
            (cond [(> low high) (void)]
                  [else (begin
                          (swap! low high)
                          (trickle-down! low (sub1 high))
                          (sorter! low (sub1 high)))]))]
    (begin
      (heapify! 1 (sub1 (vector-length V)))
      (sorter! 0 (sub1 (vector-length V))))))



(check-expect (begin
                (heap-sort-in-place! V0)
                V0)
              (vector))

(check-expect (begin
                (heap-sort-in-place! V1)
                V1)
              (vector 3 7 10 11 17))

(check-expect (begin
                (heap-sort-in-place! V2)
                V2)
              (vector 12 20 22 22 23 27 31 37 44 46 60 60 62 67 74 75 77 80 85 86))

(check-expect (begin
                (heap-sort-in-place! V3)
                V3)
              (vector 0 1 2 3 4 5 6 7 8 9))

(check-expect (begin
                (heap-sort-in-place! V4)
                V4)
              (vector 0 1 2 3 4 5 6 7 8 9))


;;------------------------------------------------
;; Heap Sort (While)
;;------------------------------------------------

(define (heap-sort-loop Vector)
  (local [;; build a max heap with loops not recursion

          ;; storing the vector by repeatedly removing the max element and restoring the heap


          ;; natnum natnum --> (void)
          ;; Purpose: Swap the elements at the given indices
          ;; Effect: V is mutated by swapping elements at given indices
          (define (swap! i j)
            (local [(define temp (vector-ref Vector i))]
              (begin
                (vector-set! Vector i (vector-ref Vector j))
                (vector-set! Vector j temp))))

          ;; natnum --> natnum
          ;; Purpose: Return the index for the right subheap's root
          (define (right-heap-root parent-index)
            (+ (* 2 parent-index) 2))
                    
          ;; natnum --> natnum
          ;; Purpose: Return the index for the left subheap's root
          (define (left-heap-root parent-index)
            (add1 (* 2 parent-index)))

          ;; natnum --> natnum
          ;; Purpose: Return the parent index in the heap
          ;; Assumption: the given index is in [0..(sub1 (vector-length V))]
          (define (parent i)
            (if (even? i)
                (quotient (sub1 i) 2)
                (quotient i 2)))

          ;; trickle-down!: [int int] --> (void)
          ;; Purpose: For the given VINTV, re-establish a heap rooted at low
          ;; Effect: Vector elements are rearranged to have a heap rooted at low
          ;; Assumption: V[low+1..high] are all heap roots
          (define (trickle-down! low high)
            (local [(define rc-index (right-heap-root low))
                    (define lc-index (left-heap-root low))]
              (cond [(> lc-index high) (void)] 
                    [(> rc-index high)      
                     (if (<= (vector-ref Vector lc-index) (vector-ref Vector low))
                         (void)
                         (begin
                           (swap! low lc-index)
                           (trickle-down! lc-index high)))]
                    [else 
                     (local [(define mc-index (if (>= (vector-ref Vector lc-index)
                                                      (vector-ref Vector rc-index))
                                                  lc-index
                                                  rc-index))]
                       (cond [(>= (vector-ref Vector low) (vector-ref Vector mc-index))
                              (void)]
                             [else (begin
                                     (swap! low mc-index)
                                     (trickle-down! mc-index high))]))])))

          
          
          ;; Signature : -> a-natnum
          ;; Purpose : It moves the high value that is being sorted back by the factor of one index every single time a vector is being processed
          ;; ,as long as the high is bigger than the low 
          (define (heapify-loop vector)
            (local [;; siganture : natnum
                    ;; Purpose : To store the highest value in the non-processed part of the vector
                    (define high 'unitialized)
                    ;; signature : natnum
                    ;; purpose : store the lowest value in the non-processed part of the vector 
                    (define low 'unitialized)
                    ;; signature : a-natnum
                    ;; Purpose : is to keep track of the vector reference of the value in the parent function
                    (define parent-index 'unitialized)
                    ;; signature : -> void
                    ;; Purpose : To make the high value in the parent vector one value smaller than the corresponding value in the child vector
                    ;; Effect : It moves the value in the parent vector back by 1 index every time a loop is processed
                    ;; invariant : After each itteration, the subvector [0, high] statisfies the max heap property
                    ;; Termination : While the the value high in the parent vector is samller than or equal to than the value in the child vector
                    ;; continue to subtract one element from the value in the parent vector untill the value for the parent-vector is less
                    ;; than the value for the child vector.
                    (define (loop-helper!)
                      (begin
                        ;; Purpose : Initialize bounds of processing, begin heapification from the root
                        ;; Effect : Set high to the last index of the vector 
                        (set! low 0)
                        (set! high (sub1 (vector-length vector)))
                        ;; Purpose: If  parent is less than child, swap them to maintain heap property
                        ;; invariant : high of the parent index will always be 1 less than the the high index of the child vector [0, parent-high-1], and [<= high parent-high]
                        (while (<= low high)
                               (begin
                                 ;; Purpose : This establishes which element will be compared and possibly swapped
                                 ;; Effect :  Compute the parent index of the current node at [high, ...]  
                                 ;; invariant : low, the number of digits in the largest value in vector[0, parent-high], and [<= high parent-high]  
                                 (set! parent-index (parent high))
                                 ;; Purpose : If  parent is less than child, swap them to maintain heap property
                                 ;; If parent is greater than or equal to child, no swap is needed
                                 ;; Effect: Move to the next element by decreasing 'high'
                                 (if (>= (vector-ref vector parent-index) (vector-ref vector high))
                                     ;; Purpose : If parent is smaller than the child it needs to be mutated
                                     ;; invariant : (preserved) [0, high] still statisfies max heap property
                                     ;; Effect : move to the next element by decreasing high
                                     (set! high (sub1 high))
                                     ;; Purpose : Swap and restore the heap property 
                                     ;; Effect : largest value trickles up, heap property is preserved
                                     ;; invariant : (preserved) [0, high] still statisfies max heap property
                                     (begin
                                       (swap! parent-index high)
                                       (trickle-down! high (sub1 (vector-length vector)))
                                       (set! high (sub1 high))
                                       ))
                                 ))))]
              (loop-helper!)))
          

          ;; Termination argument
          ;; A recursive call is only made when V[low] has 1 or 2 children.
          ;; That is, the index of any child must be less than or equal to
          ;; high. Every recursive call is made with an interval formed by
          ;; a child index and high. Eventually, the given vector interval
          ;; becomes empty or V[low} is a heap root and the mutator terminates.
    
          ;; [int int] --> (void)
          ;; Purpose: For the given VINTV, sort the vector elements
          ;; Effect: V's elements in the VINTV are rearranged in non-decreasing order
          ;; Assumption: V is a heap and given VINTV is valid for V
          
          (define (loop-sorter l h)
            (local [;; Signature : a-natnum
                    ;; Purpose : 
                    (define low 'unitialized)
                    ;; Signature : a-natnum
                    ;; Purpose : 
                    (define high 'unitialized)]
              (begin
                ;; low is set to be the start index of the heap [index. 0]
                ;; Invariant initialized : Invariant initialized : Elements in positions [high+1, end]
                (set! low l)
                ;; high is set to be the last index of the jeap ((sub1 (vector-length))) [high+1, end]
                ;; Invariant : (maintained) After each loop, the new high marks the last element of the remaining heap 
                (set! high h)
                (while (<= low high)
                       ;; Purpose : The max element at root low is swapped with the unsorted element at high
                       ;; Effect : Places the largest element at the end of the current unsorted section
                       ;; Invariant : (updated) position high is now sorted 
                       (swap! low high)
                       ;; Purpose : Restores the max-heap property in the vector from low to [high -1]
                       ;; Effect : After swapping, the root might violate heap rules , so we fix it by pushing the smaller
                       ;; value down the heap
                       ;; Invariant : Ensures the the rest of the unsorted sections maintains heap order.
                       (trickle-down! low (sub1 high))
                       ;; Purpose : Shrinks the size of the unsorted heap by 1
                       ;; Effect : One more element has reached its final place
                       ;; Invariant : (preserved) the the sorted section is [heigh+1, end] and grows with each itteration
                       (set! high (sub1 high))))))]                  
    (begin
      (heapify-loop Vector)
      (loop-sorter 0 (sub1 (vector-length Vector))))))



(check-expect (begin
                (heap-sort-loop V0)
                V0)
              (vector))

(check-expect (begin
                (heap-sort-loop V1)
                V1)
              (vector 3 7 10 11 17))

(check-expect (begin
                (heap-sort-loop V2)
                V2)
              (vector 12 20 22 22 23 27 31 37 44 46 60 60 62 67 74 75 77 80 85 86))

(check-expect (begin
                (heap-sort-loop V3)
                V3)
              (vector 0 1 2 3 4 5 6 7 8 9))

(check-expect (begin
                (heap-sort-loop V4)
                V4)
              (vector 0 1 2 3 4 5 6 7 8 9))

(check-expect (begin (heap-sort-loop V5) V5) (vector 11 13 14 35 47))
(check-expect (begin (heap-sort-loop V6) V6) (vector 6 7 8 9 10 11 12 13 14 15))
(check-expect (begin (heap-sort-loop V7) V7) (vector -85 -79 -61 -58 -53 -18 2 56 57 98))
(check-expect (begin (heap-sort-loop V8) V8) (vector -99 -85 -43 -1 4 9 28 39 50 78))
(check-expect (begin (heap-sort-loop V9) V9) (vector 9 10 11 12 13 14 15 16 17 18))
(check-expect (begin (heap-sort-loop V10) V10) (vector -81 -80 -60 -46 -36 -33 12 36 38 63))
(check-expect (begin (heap-sort-loop V11) V11) (vector 11 12 13 14 15 16 17 18 19 20))
(check-expect (begin (heap-sort-loop V12) V12) (vector -98 -97 -79 -74 -49 -46 -44 -40 3 83))
(check-expect (begin (heap-sort-loop V13) V13) (vector 13 14 15 16 17 18 19 20 21 22))
(check-expect (begin (heap-sort-loop V14) V14) (vector -73 -48 -35 -26 -20 1 5 23 59 73))
(check-expect (begin (heap-sort-loop V15) V15) (vector 15 16 17 18 19 20 21 22 23 24))
(check-expect (begin (heap-sort-loop V16) V16) (vector -94 -84 -63 -45 -21 13 26 63 97 98))
(check-expect (begin (heap-sort-loop V17) V17) (vector 17 18 19 20 21 22 23 24 25 26))
(check-expect (begin (heap-sort-loop V18) V18) (vector -96 -92 -62 -30 -21 -7 36 36 58 93))
(check-expect (begin (heap-sort-loop V19) V19) (vector 19 20 21 22 23 24 25 26 27 28))
(check-expect (begin (heap-sort-loop V20) V20) (vector -61 2 2 9 31 42 46 58 60 60))
(check-expect (begin (heap-sort-loop V21) V21) (vector 21 22 23 24 25 26 27 28 29 30))
(check-expect (begin (heap-sort-loop V22) V22) (vector -61 -31 -3 2 10 22 58 60 60 90))
(check-expect (begin (heap-sort-loop V23) V23) (vector -96 -89 -85 -82 -51 -41 17 33 70 70))
(check-expect (begin (heap-sort-loop V24) V24) (vector 24 25 26 27 28 29 30 31 32 33))
(check-expect (begin (heap-sort-loop V25) V25) (vector 15 27 30 31 34 45 50 55 74 93))
(check-expect (begin (heap-sort-loop V26) V26) (vector -96 -89 -49 -49 19 24 50 53 74 93))
(check-expect (begin (heap-sort-loop V27) V27) (vector 27 28 29 30 31 32 33 34 35 36))
(check-expect (begin (heap-sort-loop V28) V28) (vector -99 -81 -66 -58 -32 -30 -7 23 46 78))
(check-expect (begin (heap-sort-loop V29) V29) (vector -87 -84 -78 -78 -68 -49 -27 3 48 52))



;;------------------------------------------------
;; Insert Sort (Recursive)
;;------------------------------------------------


(define LON0 '())
(define LON1 '(71 81 21 28 72 19 49 64 4 47 81 4))
(define LON2 '(91 57 93 5 16 56 61 59 93 49 -3))
(define LON3 (build-list 2500 (λ (i) (- 100000 i))))
(define LON4 (build-list 200 (λ (i) (random 100000000))))
(define LON5 (build-list 1575 (λ (i) (random 10000000))))
(define LON6 (build-list 1575 (λ (i) i)))
(define LON7 '(1 2 3 4 5))
(define LON8 '(-10 -5 0 5 10))

(define V1.1 (vector -557 -576 62 -481 87 486 817 -550 -331 -953 807 -973 -202 429 -241 -952 -991 -196 -664 327
                     496 -974 -257 -786 542 -304 -461 -69 -231 -40 904 -768 747 193 -442 -451 -581 -283 330 -322
                     -306 -687 -115 800 931 -797 627 797 408 531 843 -659 332 924 984 -521 -409 -213 -838 753
                     921 -548 244 155 481 987 -321 -131 959 666 -967 -184 642 -271 -339 684 306 184 900 806
                     -825 457 -410 -243 51 -241 -444 -49 -367 -844 165 83 77 931 168 176 177 708 -136 770))

(define V2.1 (vector 58 42 17 96 83 28 6 51 13 40 33 73 5 92 10 75 77 9 87 35 44 69 1 61 59
                     30 21 38 50 63 72 36 27 3 14 25 7 46 56 19 71 39 55 85 62 26 22 76 15 12 64 2 97 11 24
                     48 4 89 47 80 45 66 20 16 60 86 70 18 90 67 98 91 8 37 100 79 65 34 32 23 99 31 84 29 78 74 68 43 94 41 95 49 53 93 88 81 57 82 52 54))

(define V3.1 (vector 12 94 3 66 98 56 63 42 68 97 74 24 87 35 91 22 83 40 60 15 86 71 2 59 34 39 33 16 19 43 36 4 58 37 90 11 55 89 14 28 84 9 6 18 79 1 81 7 17 26 8 50 95 13 62 96 32 30 20 31 92 65 10 64 25 44 77 61 38 5 29 27 85 67 23 80 48 52 73 100 76 88 41 99 21 78 46 45 75 47 72 93 70 57 69 49 53 82 51 54
                     ))

(define V4.1 (vector 87 -15 43 -91 28 -55 16 98 -26 62 -6 33 -4 84 -76 45 -97 66 74 -44 5 -70 93 -79 90 -32 -40 88 -18 -73 3 54 71 -1 -92 -46 -87 27 -48 39 59 9 -35 19 -100 13 -56 -60 94 22 -31 2 -41 21 -58 14 -10 -20 34 -5 50 11 0 96 -23 30 -81 4 -8 -95 89 -17 37 -68 38 -24 -13 49 -57 65 -14 18 26 -25 85 -62 -12 36 63 -7 1 60 20 -3
                     ))

(define V5.1 (vector -52 73 -9 36 -34 22 -61 27 66 -39 47 -15 30 -42 -70 89 -26 -1 98 75 -12 -64 -36 93 -29 84 0 -49 -28 8 6 -33 38 59 3 -43 -86 -84 60 53 -38 32 -76 14 -91 -17 -2 5 -92 1 -78 20 -20 44 -27 70 26 11 -80 -51 -90 35 86 -95 -18 77 -65 58 23 7 -31 39 -19 43 63 -30 90 24 -71 -44 10 -6 13 4 85 34 17 -57 -25 100 -100 64 -16 48
                     ))

(define V6.1 (vector 41 -33 5 -73 70 -96 92 -44 28 -21 84 -48 87 -60 38 -100 31 7 -79 55 -93 20 14 -56 69 -27 -12 62 -59 33 -16 36 3 -53 64 -17 -18 88 -5 -32 27 10 -31 86 -25 97 13 -76 54 -8 24 -10 72 -81 -4 9 74 -65 22 -91 80 -86 0 -30 -63 34 -83 -99 -68 29 -39 12 52 -42 15 85 -9 6 44 59 30 -13 -7 -24 -14 46 49 19 -47 -67 78 -22 -38 -35
                     ))

(define V61.1 (vector -87 49 -43 73 -75 38 -7 25 -28 77 20 -20 81 -98 -96 2 12 -46 95 0 -93 10 50 -80 72 -58 -11 59 -65 17 26 66 -9 -71 -51 31 91 48 -92 -36 -52 55 35 68 -78 -76 8 -2 -50 64 -26 97 -66 -64 33 45 83 -37 -1 -32 30 18 -22 -61 75 -13 14 87 -45 61 -100 -15 -34 37 36 -10 13 -30 -88 23 -74 96 6 -21 -16 1 -67 34 -63 -4 44 70 -3 29
                      ))

(define V7.1 (vector -84 41 -49 64 35 -95 -56 47 -3 27 -32 76 -81 -24 7 2 70 -40 62 -77 -28 96 -60 -67 31 15 90 12 -59 1 -97 -35 56 -2 -83 42 48 -53 -4 79 -17 -58 -55 -37 -36 10 -13 88 -98 6 -76 -89 -30 22 86 -38 -21 100 68 73 -50 -25 24 85 26 -93 -46 87 -9

                     ))

;;------------------------------------------------
;; Insert Sort (Recursive)
;;------------------------------------------------

;; Signature : (Vectorof Number) -> Void
;; Purpose: Sort the given vector in-place using recursive insertion sort.
;; Effect: Mutates the input vector so that its elements are rearranged in non-decreasing order.
;; Invariant: After every call to insert-helper, the subvector vector[0..low-1] is sorted.                
(define (Insert-vector vector)
  (local [;; Signature : a-natnum
          ;; Purpose : Tracks the starting index of the unprocessed part of the vector
          (define low 'unitialized)
          ;; Signature : a-natnum
          ;; Purpose : Tracks the upper index of the vector
          (define high 'unitialized)
          ;; Signature : a-natnum
          ;; Purpose : Temporarily stores a value during swap
          (define temp 'unitialized)
          ;; Signature : a-natnum -> Void
          ;; Purpose: Swap the elements at positions i and j in the vector vec.
          ;; Effect: Mutates vec by swapping the values at indices i and j.
          (define (swap! i j)
            (begin
              ;; Storing the vector location for the value of i temprarily inside the temp function
              (set! temp (vector-ref vector i))
              ;; set index i to the value at index j
              (vector-set! vector i (vector-ref vector j))
              ;; setting j back to its original value
              (vector-set! vector j temp))) 

          ;; Signature : a-natnum -> Void
          ;; Purpose: Recursively move the element at index `high` to its correct position
          ;; in the sorted portion of the vector (left side).
          ;; Effect : Swaps elements if needed to maintain sorted order.
          ;; Invariant: At each recursive step, vector[0..high-1] is sorted and we are
          ;;           inserting vector[high] into the correct spot.
          ;; Horology:
          ;; - If high is 0, we've reached the beginning: stop.
          ;; - If the element at high-1 is greater than the one at high,
          ;;   we swap them and call insert again with (high - 1).
          ;; - If the left neighbor is smaller or equal, the element is correctly placed.
          (define (insert high)
            (cond [(= high 0)
                   (void)]
                  [(> (vector-ref vector (- high 1))(vector-ref vector high))
                   (begin
                     (swap! (- high 1) high)
                     (insert (- high 1)))]
                  [else (void)]))
          
          ;; Signature : a-natnum a-natnum -> Void
          ;; Purpose: Recursively walk through the vector from `low` to `high`,
          ;;          calling insert at each step to sort the element at position `low`.
          ;; Effect : Mutates the vector by sorting it one element at a time.
          ;; Invariant: After processing each low, vector[0..low] is sorted.
          (define (insert-helper low high)
            (if (> low high)
                (void)
                (begin
                  (insert low)
                  (insert-helper (+ low 1) high))))]
    (insert-helper 1 (- (vector-length vector) 1))))

;; tests
(define V222 (vector 10 11 -5 3 1 4))
(check-expect (begin
                (Insert-vector V222)
                V222)
              (vector -5 1 3 4 10 11))

;;------------------------------------------------
;; Insert Sort (While)
;;------------------------------------------------

;; Insert-vector-loop : (Vectorof Number) -> Void
;; Purpose: Sort the given vector in-place using a while-loop version of insertion sort.
;; Effect : Mutates the input vector to arrange elements in non-decreasing order.
;; Invariant: At each iteration of insert-helper-loop, the subvector vector[0..low-1] is sorted.
(define (Insert-vector-loop vector)
  (local [;; Signature : a-natnum
          ;; Purpose : Tracks the lower index of the loop
          (define low 'unitialized)
          ;; Signature : a-natnum
          ;; Purpose : Tracks the upper index during element comparisons
          (define high 'unitialized)
          ;; Signature : a-natnum
          ;; Purpose : Temporarily holds a value during swapping
          (define temp 'unitialized)
          ;; Signature : a-natnum -> Void
          ;; Purpose: Swap the elements at positions i and j in the vector vec.
          ;; Effect: Mutates vec by swapping the values at indices i and j.
          (define (swap! i j)
            (begin
              ;; Storing the vector location for the value of i temprarily inside the temp function
              (set! temp (vector-ref vector i))
              ;; set index i to the value at index j
              (vector-set! vector i (vector-ref vector j))
              ;; setting j back to its original value
              (vector-set! vector j temp))) 
          ;; insert-loop : Nat -> Void
          ;; Purpose: Insert the element at position `index` into the sorted portion [0..index-1].
          ;; Effect : Uses a while loop to push the element left until it is correctly placed.
          ;; Invariant: At each loop iteration, vector[0..high-1] is sorted and element at high is being compared.
          ;; Horology:
          ;;   - Set high = index
          ;;   - While high > 0 and vector[high-1] > vector[high], swap them
          ;;   - Decrement high each time to continue comparison leftward
          (define (insert-loop index)
            (local[
                   (define high 'unitialized)]
              (begin
                (set! high index)
                (while (and (not (= high 0)) (> (vector-ref vector (- high 1))(vector-ref vector high)))
                   
                       (begin
                         (swap! high (- high 1))
                         (set! high (- high 1)))))))
  
          ;; insert-loop : Nat -> Void
          ;; Purpose: Insert the element at position `index` into the sorted portion [0..index-1].
          ;; Effect : Uses a while loop to push the element left until it is correctly placed.
          ;; Invariant: At each loop iteration, vector[0..high-1] is sorted and element at high is being compared.
          ;; Horology:
          ;;   - Set high = index
          ;;   - While high > 0 and vector[high-1] > vector[high], swap them
          ;;   - Decrement high each time to continue comparison leftward
          (define (insert-helper-loop index high)
            (local [
                    (define low 'unitialized)]

                    

              (begin
                (set! low index)
                    
                (while (<= low high)
                       (begin
                         (insert-loop low)
                         (set! low (+ low 1) ))))))]
    ;; Start sorting from index 1 up to the last element
    (insert-helper-loop 1 (- (vector-length vector) 1))))

;; tests
#| (check-expect (begin
                (Insert-vector-loop V1.1)
                V1.1)
              (vector -1000 -991 -974 -973 -967 -952 -953 -948 -944 -938 -934 -931 -930 -929 -925 -920 -918 -912 -900 -894 -891 -890 -888 -885 -884 -880 -874 -870 -868 -860 -859 -857 -850 -844 -838 -825 -824 -797 -786 -781 -768 -764 -762 -750 -748 -747 -687 -664 -659 -581 -576 -550 -548 -521 -461 -451 -444 -442 -410 -409 -410 -404 -367 -339 -331 -322 -321 -306 -304 -283 -271 -257 -243 -241 -241 -231 -213 -202 -196 -184 -136 -131 -115 -69 -49 -40 51 62 77 83 87 155 165 168 176 177 184 193 244 306 327 330 332 408 429 457 481 486 496 531 542 627 642 666 684 708 747 753 770 800 806 807 817 843 900 921 924 931 959 984 987))
|#

(check-expect (begin
                (Insert-vector-loop V2.1)
                V2.1)
              (vector 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100))

(check-expect (begin
                (Insert-vector-loop V3.1)
                V3.1)
              (vector 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99 100))
#|
(check-expect (begin
                (Insert-vector-loop V4.1)
                V4.1)
              (vector -100 -95 -92 -91 -90 -89 -87 -86 -85 -84 -83 -81 -80 -79 -78 -77 -76 -75 -74 -73 -72 -71 -70 -69 -68 -67 -66 -65 -64 -63 -62 -61 -60 -59 -58 -57 -56 -55 -54 -53 -52 -51 -50 -49 -48 -47 -46 -45 -44 -43 -42 -41 -40 -39 -38 -37 -36 -35 -34 -33 -32 -31 -30 -29 -28 -27 -26 -25 -24 -23 -22 -21 -20 -19 -18 -17 -16 -15 -14 -13 -12 -11 -10 -9 -8 -7 -6 -5 -4 -3 -2 -1 0 1 2 3 4 5 9 11 13 14 16 18 19 20 21 22 26 27 28 30 33 34 36 37 38 39 43 45 49 50 54 59 60 62 63 66 71 74 84 87 88 89 90 93 94 96 98))
|#
#|
(check-expect (begin
                (Insert-vector-loop V5.1)
                V5.1)
              (vector -100 -95 -92 -91 -90 -86 -84 -80 -78 -76 -71 -70 -65 -64 -62 -61 -57 -56 -52 -51 -50 -49 -48 -47 -46 -45 -44 -43 -42 -41 -40 -39 -38 -36 -35 -34 -33 -32 -31 -30 -29 -28 -27 -26 -25 -24 -23 -22 -21 -20 -19 -18 -17 -16 -15 -14 -13 -12 -11 -10 -9 -8 -7 -6 -4 -3 -2 -1 0 1 2 3 4 5 6 7 8 10 11 13 14 17 20 22 23 24 26 27 30 32 34 35 36 38 39 43 44 47 48 53 58 59 60 63 64 66 70 73 75 77 84 85 86 89 90 93 98))
|#


;;------------------------------------------------
;; Quick Sort (While)
;;------------------------------------------------
;; (vectorof number) --> (void)
;; Purpose: Sort the given vector in nondecreasing order
;; Effect: Given vector elements are rearranged in place
(define (qs-loop V)
  (local [;; natnum natnum --> (void)
          ;; Purpose: Swap the elements at the given indices
          ;; Effect: V is mutated by swapping elements at given indices
          (define (swap! i j)
            (local [(define temp (vector-ref V i))]
              (begin
                (vector-set! V i (vector-ref V j))
                (vector-set! V j temp))))

          ;; number [int int] --> natnum
          ;; Purpose: Find first index <= high, i, such that V[i] <= given pivot
          ;; Assumption: V[low] = pivot
          (define (find<= pivot  l h)
            (local [
                    (define low 'unitialized)

                    (define high 'unitialized)]
              (begin
                (set! low l)
                (set! high h)
                (while (and (<= low high) (> (vector-ref V high) pivot))
                       (set! high (sub1 high)))
                high)))
          
          ;; number [int int] --> natnum
          ;; Purpose: Find first index >= low, i, such that V[i] > given pivot
          ;;          if it exists. Otherwise, return high + 1
          (define (find> pivot  l h)
            (local [
                    (define low 'unitialized)

                    (define high 'unitialized)]

              (begin
                (set! low l)
                (set! high h)
                      
                (while (and (<= low high)
                            (<= (vector-ref V low) pivot))
                       (set! low (add1 low)))
                low)))
          
          ;; number [int int] --> natnum
          ;; Purpose: Return the position of the pivot in the sorted V
          ;; How: The smallest index of a vector element > pivot and the largest
          ;;      index of an element <= to the pivot are found. If they form an
          ;;      empty vector interval the largest index of an element <= to the
          ;;      pivot is returned as the position of the pivot in the sorted
          ;;      vector. Otherwise, the two indexed values are swapped and the
          ;;      partitioning process continues with the vector interval between
          ;;      the two indices.
          ;; Effect: V's elements are rearranged so that all elements before and including
          ;;         the pivot position in sorted V are <= to the pivot and all elements
          ;;         after the pivot position in sorted V are > to the pivot
          
          
          (define (partition! pivot l h)
            (local [(define first>pivot 'unitialized)
                    
                    (define first<=pivot 'unitialized)

                    (define low 'unitialized)

                    (define high 'unitialized)

                    ]

              (begin
                (set! low l)
                (set! high h)
                (set! first>pivot (find> pivot low high))
                (set! first<=pivot (find<= pivot low high))

                (while (<= first>pivot first<=pivot)
                       (begin
                         (swap! first>pivot first<=pivot)
                         (set! low first>pivot)
                         (set! high first<=pivot)
                         (set! first>pivot (find> pivot low high))
                         (set! first<=pivot (find<= pivot low high))))
                first<=pivot)))
          ;; Termination Argument
          ;; Every recursive call is made with a smaller vector interval
          ;; that does not contain the beginning numbers <= to the pivot
          ;; and the ending numbers > pivot. Eventually, the recursive call
          ;; is made with an empty vector interval and the function halts.
          

          ;; [int int] --> (void)
          ;; Purpose: Sort V's elements in the given vector interval in nondecreasing order
          ;; How: The vector is partitioned in two. The first element is placed in the vector
          ;;      position between the elements <= to it and the elements > than it. The
          ;;      The vector intervals for the two parts of the partition are recursively sorted
          ;; Effect: Vector elements in the given vector interval are sorted in place
          (define (qs-aux!  low high)
            (if (> low high)
                (void)
                (local [(define pivot (vector-ref V low))
                        (define pivot-pos (partition! pivot low high))]
                  (begin
                    (swap! low pivot-pos)
                    (qs-aux! low (sub1 pivot-pos))
                    (qs-aux! (add1 pivot-pos) high)))))
          ;; Termination Argument
          ;; A given nonempty vector interval is divided into two smaller vector
          ;; intervals and these are recursively processed. Eventually, the given
          ;; vector interval is empty and the function halts.
                  
          ]
    (qs-aux! 0 (sub1 (vector-length V)))))

;;------------------------------------------------
;; Quick Sort (Recursive)
;;------------------------------------------------

(define (qs-in-place! V)
  (local [;; natnum natnum --> (void)
          ;; Purpose: Swap the elements at the given indices
          ;; Effect: V is mutated by swapping elements at given indices
          (define (swap! i j)
            (local [(define temp (vector-ref V i))]
              (begin
                (vector-set! V i (vector-ref V j))
                (vector-set! V j temp))))

          ;; number [int int] --> natnum
          ;; Purpose: Find first index <= high, i, such that V[i] <= given pivot
          ;; Assumption: V[low] = pivot
          (define (find<= pivot low high)
            (if (or (> low high)
                    (<= (vector-ref V high) pivot))
                high
                (find<= pivot low (sub1 high))))

          ;; number [int int] --> natnum
          ;; Purpose: Find first index >= low, i, such that V[i] > given pivot
          ;;          if it exists. Otherwise, return high + 1
          (define (find> pivot low high)
            (if (or (> low high)
                    (> (vector-ref V low) pivot))
                low
                (find> pivot (add1 low) high)))
          
          ;; number [int int] --> natnum
          ;; Purpose: Return the position of the pivot in the sorted V
          ;; How: The smallest index of a vector element > pivot and the largest
          ;;      index of an element <= to the pivot are found. If they form an
          ;;      empty vector interval the largest index of an element <= to the
          ;;      pivot is returned as the position of the pivot in the sorted
          ;;      vector. Otherwise, the two indexed values are swapped and the
          ;;      partitioning process continues with the vector interval between
          ;;      the two indices.
          ;; Effect: V's elements are rearranged so that all elements before and including
          ;;         the pivot position in sorted V are <= to the pivot and all elements
          ;;         after the pivot position in sorted V are > to the pivot
          (define (partition! pivot low high)
            (local [(define first>pivot (find> pivot low high))
                    (define first<=pivot (find<= pivot low high))]
              (if (> first>pivot first<=pivot)
                  first<=pivot
                  (begin
                    (swap! first>pivot first<=pivot)
                    (partition! pivot
                                first>pivot
                                first<=pivot)))))
          ;; Termination Argument
          ;; Every recursive call is made with a smaller vector interval
          ;; that does not contain the beginning numbers <= to the pivot
          ;; and the ending numbers > pivot. Eventually, the recursive call
          ;; is made with an empty vector interval and the function halts.
          

          ;; [int int] --> (void)
          ;; Purpose: Sort V's elements in the given vector interval in nondecreasing order
          ;; How: The vector is partitioned in two. The first element is placed in the vector
          ;;      position between the elements <= to it and the elements > than it. The
          ;;      The vector intervals for the two parts of the partition are recursively sorted
          ;; Effect: Vector elements in the given vector interval are sorted in place
          (define (qs-aux! low high)
            (if (> low high)
                (void)
                (local [(define pivot (vector-ref V low))
                        (define pivot-pos (partition! pivot low high))]
                  (begin
                    (swap! low pivot-pos)
                    (qs-aux! low (sub1 pivot-pos))
                    (qs-aux! (add1 pivot-pos) high)))))
          ;; Termination Argument
          ;; A given nonempty vector interval is divided into two smaller vector
          ;; intervals and these are recursively processed. Eventually, the given
          ;; vector interval is empty and the function halts.
                  
          ]
    (qs-aux! 0 (sub1 (vector-length V)))))

(check-expect (begin
                (qs-in-place! V0)
                V0)
              (vector))

(check-expect (begin
                (qs-in-place! V1)
                V1)
              (vector 3 7 10 11 17))

(check-expect (begin
                (qs-in-place! V2)
                V2)
              (vector 12 20 22 22 23 27 31 37 44 46 60 60 62 67 74 75 77 80 85 86))

(check-expect (begin
                (qs-in-place! V3)
                V3)
              (vector 0 1 2 3 4 5 6 7 8 9))

(check-expect (begin
                (qs-in-place! V4)
                V4)
              (vector 0 1 2 3 4 5 6 7 8 9))

(define (quick-sorting a-lon)
  (if (empty? a-lon) ;; O(n)
      '()
      ;; splitting O(lg n), append O(n)
      (local [(define SMALLER= (filter (λ (i) (<= i (first a-lon)))
                                       (rest a-lon)))
              (define GREATER  (filter (λ (i) (> i (first a-lon)))
                                       (rest a-lon)))]
        (append (quick-sorting SMALLER=)
                (cons (first a-lon)
                      (quick-sorting GREATER))))))

(define TL (build-list 15000 (λ (i) i)))
(define TV (list->vector TL))

(define RTL (time (quick-sorting TL)))
(define RTV (time (qs-in-place! TV)))
           

#|
;(define T1 (time (insertion-sorting LON3)))
;(define T2 (time (insertion-sorting2 LON3)))
(define T1 (time (insertion-sorting LON5)))
(define T2 (time (insertion-sorting2 LON5)))
(define T3 (time (insertion-sorting LON5)))
(define T4 (time (insertion-sorting2 LON5)))
(define T5 (time (insertion-sorting LON5)))
(define T6 (time (insertion-sorting2 LON5)))
(define T7 (time (insertion-sorting LON5)))
(define T8 (time (insertion-sorting2 LON5)))
(define T9 (time (insertion-sorting LON5)))
(define T10 (time (insertion-sorting2 LON5))) |#
                                



;;-----------------------------------------
;; Radix Sort
;;-----------------------------------------

;; Sample vectors
(define vect-1 (vector 2 4 7 3 5))
(define vect-2 (vector 0 0 0 0 0))
(define vect-3 (vector 0 1 2 3 4 5 6 7 8 9))
(define vect-4 (vector 123 65 -7 2 85 -18 9026))

(define VR0 (vector))
(define VR1 (vector 10 3 7 17 11))
(define VR2 (vector 31 46 60 22 74 22 27 60 20 44 23 85 86 67 12 75 80 77 62 37))
(define VR3 (build-vector 10 (λ (i) i)))
(define VR4 (build-vector 10 (λ (i) (sub1 (- 10 i)))))

;; (vectorof integer) → natnum
;; Purpose: Returns the number of decimal digits in the element of vec
;;          with the largest absolute value between [low, high]
(define (max-vec-digit vec)
  (local [;; number
          ;; Purpose: Lowest boundary of a vector interval
          (define low (void))

          ;; number
          ;; Purpose: Highest boundary of a vector interval
          (define high (void))

          ;; number
          ;; Purpose: Accumulator tracking the current maximum value
          (define accum-max (void))

          ;; (vectorof number) → number
          ;; Purpose: Find the largest absolute value in a vector
          ;; How:
          ;; 1.) Checks if the index called is equal to the length of the vector stops function and returns the stored max
          ;; 2.) Adds 1 to the current index to call the next number in the vector
          ;; 3.) Checks if the absolute value of the current index is greater than the max, if it is store it in max
          (define (max-abs a-index accum-max)
            (if (> a-index high)
                accum-max
                (max-abs
                 (add1 a-index)
                 (if (> (abs (vector-ref vec a-index)) (abs accum-max))
                     (vector-ref vec a-index)
                     accum-max))))
          
          ;; integer → natnum
          ;; Purpose: Computes the number of digits in the absolute value of a number
          (define (num-length n)
            (string-length (number->string (abs n))))]
    (begin
      ;; Precondition: Low = Void
      ;; High=void
      ;; accum-max=void
      (set! low 0)
      (set! high (sub1 (vector-length vec)))
      (set! accum-max (vector-ref vec low))
      (num-length (max-abs low accum-max)))))

;;Postcondition: low = 0
;;high = vector-length-1
;;accum-max = result of max-abs

;; Termination Argument: The max-abs function goes through a vector starting at a given index,
;; checking the absolute value of each index in the vector and adding 1 to the index with
;; each call, ensuring recursion. If the index value is greater than the length of the vector,
;; the function has no more digits to check and stops.
  
;; Tests for vector-max-digit-count:
(check-expect (max-vec-digit (vector 3 100 42 7 9))   3)
(check-expect (max-vec-digit (vector -12 5 -9 0))     2)  
(check-expect (max-vec-digit (vector 7))              1)  
(check-expect (max-vec-digit (vector 123 45 -6789))   4)  
(check-expect (max-vec-digit (vector 0 0 0))          1)

#|

A bucket of integers, boi, is an interface which does the following:
-adding integers to bucket
-dumping integers from bucket into vector
-returning the size of given bucket
-returning the elements of given bucket

|#

;; -> boi
;; Purpose: Constructs a bucket of integers object
(define (make-int-bucket)
  (local [;; -> (void)
          ;; Purpose: Vector containing integers
          (define bucket (void))

          ;; natnum
          ;; Purpose: Stores the size of a bucket
          (define bucket-size (void))

          ;; vect -> (void)
          ;; Purpose: Initializes a bucket and its size
          (define (initalize! vec)
            (begin
              ;;Precondition: Bucket is Void
              ;; bucket-size is void
              (set! bucket (make-vector (vector-length vec) (void)))
              (set! bucket-size 0)))
          ;;Postcondition: Bucket is a vector of void
          ;;bucket-size is 0

          ;; int -> (void)
          ;; Purpose: Adds a given int into a given index in a bucket
          ;; Effect: The given int is added into the bucket
          (define (add! an-int)
            (begin
              ;; Precondition: Bucket is a vector 
              ;; Bucket-size is a natnum
              (vector-set! bucket bucket-size an-int)
              (set! bucket-size (add1 bucket-size))))
          ;;Postcondition: Bucket is now a vector with an added integer
          ;; Bucket-size is increased by 1

          ;; vector number -> (void)
          ;; Purpose: Dumps all existing elements into a vector starting at a given index
          ;; Effect: Bucket is emptied and its contents are dumped into a new vector
          (define (dump! vec a-vec-index)
            (local [;; -> Void
                    ;; Purpose: Define the current index of a vect
                    (define cur-index (void))

                    ;; index -> (void)
                    ;; Purpose: To traverse a bucket and dump its elements into a larger vector
                    (define (dump-helper a-buc-index)
                      ;; Invariant: cur-index - bucket-size = unprocessed part of vector
                      (if (> a-buc-index (sub1 bucket-size))
                          ;; both portions of the vector are dumped
                          (set! bucket-size 0) 
                          (begin
                            ;; cur-index - bucket-size = unprocessed part of vector
                            (vector-set! vec cur-index (vector-ref bucket a-buc-index))
                            ;; cur-index = buc-index
                            (vector-set! bucket a-buc-index (void))
                            ;; buc-index = void and low to buc-index is proccessed
                            (set! cur-index (add1 cur-index))
                            ;; cur-index + 1 - bucket-size = unproccessed part of vector
                            (dump-helper (add1 a-buc-index)))))

                    ;; Termination Argument: This function takes elements from a bucket to prepare for
                    ;; dumping into a vector, starting at 0. It adds 1 to the current index after each
                    ;; call, ensuring recursion. If the bucket index is greater than the length
                    ;; of the vector, there are no more bucket indexes to check for elems in and
                    ;; the function stops.
                    ] 
              (begin
                (set! cur-index a-vec-index)
                (dump-helper 0))))
          
          ;; -> natnum
          ;; Purpose: Returns the size of the given bucket
          (define (size!) bucket-size)

          ;; -> (vectorof int)
          ;; Purpose: Provides the elements of a bucket
          (define (elems!) bucket)
          
          ;; message dispatcher
          (define (bucket-integer-object a-message)
            (cond [(eq? a-message 'init) initalize!]
                  [(eq? a-message 'add) add!]
                  [(eq? a-message 'dump) dump!]
                  [(eq? a-message 'size) size!]
                  [(eq? a-message 'elems) elems!]
                  [else (error 'bucket-integer-object
                               (format "Unknown message received: ~s" a-message))]))]
    bucket-integer-object))


;; Sample buckets of integers
(define boi-1 (make-int-bucket))
(define boi-2 (make-int-bucket))

;; boi vector -> (void)
;; Purpose: Initializes the given bucket with a vector
(define (init-bucket! boi vec) ((boi 'init) vec))

;; boi number -> (void)
;; Purpose: To add integers into the boi
;; Effect: Add the given integer into the boi
(define (add-integer! boi int)((boi 'add) int))

;; Tests using sample computations for add-integer!
(check-expect (begin
                (init-bucket! boi-1 vect-1)
                (add-integer! boi-1 3)
                (add-integer! boi-1 5)
                (get-elems! boi-1))
              (vector 3 5 (void) (void) (void)))

(check-expect (begin
                (init-bucket! boi-2 vect-2)
                (add-integer! boi-2 1)
                (add-integer! boi-2 2)
                (add-integer! boi-2 9)
                (get-elems! boi-2))
              (vector 1 2 9 (void) (void)))

(check-expect (begin
                (init-bucket! boi-1 vect-1)
                (add-integer! boi-1 7)
                (add-integer! boi-1 8)
                (get-elems! boi-1))
              (vector 7 8 (void) (void) (void)))

(check-expect (begin
                (init-bucket! boi-2 vect-2)
                (add-integer! boi-2 -3)
                (get-elems! boi-2))
              (vector -3 (void) (void) (void) (void)))

;; boi vect index -> (void)
;; Purpose: Dumps all of the elements stored in the bucket into a given vector.
;; Effect: Empties the bucket by moving its contents into the target vector, starting at a given index.
(define (dump-bucket! boi vect index) ((boi 'dump) vect index))

;; Tests using sample computations for dump-bucket!
(check-expect (begin
                (init-bucket! boi-1 vect-1)
                (add-integer! boi-1 25)
                (add-integer! boi-1 13)
                (add-integer! boi-1 84)
                (add-integer! boi-1 61)
                (dump-bucket! boi-1 vect-1 1)
                vect-1)
              (vector 2 25 13 84 61))

(check-expect (begin
                (init-bucket! boi-2 vect-2)
                (add-integer! boi-2 5)
                (add-integer! boi-2 3)
                (add-integer! boi-2 8)
                (dump-bucket! boi-2 vect-2 2)
                vect-2)
              (vector 0 0 5 3 8))

(check-expect (begin
                (init-bucket! boi-1 vect-3)
                (add-integer! boi-1 2)
                (add-integer! boi-1 1)
                (add-integer! boi-1 4)
                (add-integer! boi-1 -6)
                (add-integer! boi-1 9)
                (dump-bucket! boi-1 vect-3 0)
                vect-3)
              (vector 2 1 4 -6 9 5 6 7 8 9))

;; boi -> number
;; Purpose: To return the size of the boi
(define (get-size! boi) ((boi 'size)))

;; Tests using sample compuations for get-size!
(check-expect (begin
                (init-bucket! boi-1 vect-1)
                (add-integer! boi-1 3)
                (add-integer! boi-1 5)
                (get-size! boi-1))
              2)

(check-expect (begin
                (init-bucket! boi-2 vect-2)
                (add-integer! boi-2 5)
                (add-integer! boi-2 6)
                (add-integer! boi-2 4)
                (add-integer! boi-2 7)
                (add-integer! boi-2 8)
                (get-size! boi-2))
              5)

(check-expect (begin
                (init-bucket! boi-1 vect-1)
                (get-size! boi-1))
              0)

;; boi -> number
;; Purpose: To return a vector containing the elements of the boi
(define (get-elems! boi) ((boi 'elems)))

;; Tests using sample computations for get-elems!
(check-expect (begin
                (init-bucket! boi-1 vect-1)
                (add-integer! boi-1 3)
                (add-integer! boi-1 5)
                (get-elems! boi-1))
              (vector 3 5 (void) (void) (void)))

(check-expect (begin
                (init-bucket! boi-2 vect-2)
                (add-integer! boi-2 2)
                (add-integer! boi-2 7)
                (add-integer! boi-2 1)
                (add-integer! boi-2 9)
                (add-integer! boi-2 10)
                (get-elems! boi-2))
              (vector 2 7 1 9 10))
;;;;;;;; LINES
;; (vectorof int) -> (vectorof int)

(define (radix-sort! vec)
  (if (= (vector-length vec) 0)
      (void)
      (local [;; number
              ;; Purpose: Lowest value of a vector
              (define low (void))

              ;; number
              ;; Purpose: Highest value of a vector
              (define high (void))

              ;; natnum
              ;; Purpose: Stores amount of calls
              (define cur-digit-place (void))

              ;; natnum
              ;; Purpose: Stores the number of digits for the maximum value in a vector
              (define max-digits (void))

              ;; natnum natum -> natnum
              ;; Purpose: Finds the digit value of a number at a given digit-place
              (define (get-digit a-num)
                (remainder (quotient (abs a-num) (expt 10 cur-digit-place)) 10))

              ;; boi
              ;; Purpose: Buckets used for sorting,
              ;;          divided between positive
              ;;          and negative ints.
              (define BOI-N9 (make-int-bucket))
              (define BOI-N8 (make-int-bucket))
              (define BOI-N7 (make-int-bucket))
              (define BOI-N6 (make-int-bucket))
              (define BOI-N5 (make-int-bucket))
              (define BOI-N4 (make-int-bucket))
              (define BOI-N3 (make-int-bucket))
              (define BOI-N2 (make-int-bucket))
              (define BOI-N1 (make-int-bucket))
              (define BOI-0 (make-int-bucket))
              (define BOI-1 (make-int-bucket))
              (define BOI-2 (make-int-bucket))
              (define BOI-3 (make-int-bucket))
              (define BOI-4 (make-int-bucket))
              (define BOI-5 (make-int-bucket))
              (define BOI-6 (make-int-bucket))
              (define BOI-7 (make-int-bucket))
              (define BOI-8 (make-int-bucket))
              (define BOI-9 (make-int-bucket))

              ;; number -> bucket
              ;; Purpose: Selects a bucket by digit
              (define (get-boi a-num)
                (if (< a-num 0)
                    (cond [(= (get-digit a-num) 9) BOI-N9]
                          [(= (get-digit a-num) 8) BOI-N8]
                          [(= (get-digit a-num) 7) BOI-N7]
                          [(= (get-digit a-num) 6) BOI-N6]
                          [(= (get-digit a-num) 5) BOI-N5]
                          [(= (get-digit a-num) 4) BOI-N4]
                          [(= (get-digit a-num) 3) BOI-N3]
                          [(= (get-digit a-num) 2) BOI-N2]
                          [(= (get-digit a-num) 1) BOI-N1]
                          [(= (get-digit a-num) 0) BOI-0])
                    (cond [(= (get-digit a-num) 0) BOI-0]
                          [(= (get-digit a-num) 1) BOI-1]
                          [(= (get-digit a-num) 2) BOI-2]
                          [(= (get-digit a-num) 3) BOI-3]
                          [(= (get-digit a-num) 4) BOI-4]
                          [(= (get-digit a-num) 5) BOI-5]
                          [(= (get-digit a-num) 6) BOI-6]
                          [(= (get-digit a-num) 7) BOI-7]
                          [(= (get-digit a-num) 8) BOI-8]
                          [(= (get-digit a-num) 9) BOI-9])))

              ;; natnum -> (void)
              ;; Purpose: Distributes the elements of a vector into individual buckets
              ;; Effect: Elements are distributed into individual buckets based on their digit
              ;; Invariant: a-vec-index < high ∧
              ;;             ∀ i ∈ [low...a-vec-index - 1], vec[i] ∈ correct bucket
              (define (distribute-elems! a-vec-index)
                (if (> a-vec-index high)
                    (void)
                    ;; ∀ i ∈ [low..high], vec[i] ∈ correct bucket for cur-digit-place
                    (begin
                      ;; a-vec-index < high ∧ vec[a-vec-index] is unprocessed
                      (add-integer!
                       (get-boi (vector-ref vec a-vec-index))
                       (vector-ref vec a-vec-index))
                      ;; a-vec-index < high ∧ vec[a-vec-index] inserted into correct bucket
                      (distribute-elems! (add1 a-vec-index)))))
              ;; ∀ i ∈ [low..high], vec[i] ∈ correct bucket for cur-digit-place

              ;; vector 
              ;; Purpose: Vector storing all the possible buckets
              (define boi-vector
                (vector BOI-N9 BOI-N8 BOI-N7 BOI-N6
                        BOI-N5 BOI-N4 BOI-N3 BOI-N2
                        BOI-N1 BOI-0 BOI-1 BOI-2 BOI-3
                        BOI-4 BOI-5 BOI-6 BOI-7 BOI-8 BOI-9))

              ;; natnum -> (void)
              ;; Purpose: Dumps all the bucket elements back into the main vector and resets buckets
              ;; Effect: Buckets are cleared after dumping to prevent value accumulation
              ;; Invariant:  ∀ b ∈ [0..cur-bucket-1], boi-vector[b] dumped into vec correctly ∧
              ;;             a-vec-index = total number of elements dumped so far
              (define (dump-elems-into-main! cur-bucket a-vec-index)
                (if (>= cur-bucket (vector-length boi-vector))
                    (void)
                    ;; ∀ b ∈ [0..18], contents of boi-vector[b] are in vec in correct order ∧ buckets cleared
                    (local [(define cur-boi  (vector-ref boi-vector cur-bucket))
                            (define boi-size (get-size! cur-boi))]
                      (begin
                        ;; cur-boi = boi-vector[cur-bucket], not yet dumped
                        (dump-bucket! cur-boi vec a-vec-index)
                        ;; vec[a-vec-index..a-vec-index + boi-size -1] = contents of cur-boi ∧ cur-boi cleared
                        (dump-elems-into-main! (add1 cur-bucket) (+ a-vec-index boi-size))))))
              ;; ∀ b ∈ [0..18], contents of boi-vector[b] are in vec in correct order ∧ buckets cleared

              ;; -> (void)
              ;; Purpose: Recursively sorts the given vector
              ;; Invariant: cur-digit-place <= max-digits ∧
              ;;            vec is sorted by all digit places < cur-digit-place
              (define (radix-helper!)
                (if (> cur-digit-place max-digits)
                    ;; vec is fully sorted
                    (void) 
                    (begin
                      ;; Elements in vec are sorted by digits < cur-digit-place
                      (distribute-elems! low)
                      ;; Buckets contain elements grouped by digit at cur-digit-place
                      (dump-elems-into-main! 0 0)
                      ;; All elements restored to vec sorted up to cur-digit-place
                      (set! cur-digit-place (add1 cur-digit-place))
                      ;; vec is sorted by digits = new cur-digit-place
                      (radix-helper!))))
              ;; vec is fully sorted


              ;; Termination Argument: The cur-digit-place represents the digit place that
              ;;                       radix-sort is checks at (ones, tens, hundreds, etc.)
              ;;                       If this digit place is larger than the largest number of digits
              ;;                       of all the elements in the vector, the function stops, as there are
              ;;                       no more digit places that the sorting function needs to check.
              ]
        (begin
          (set! low 0)
          (set! high (sub1 (vector-length vec)))
          (set! max-digits (max-vec-digit vec))
          (set! cur-digit-place 0)
          (init-bucket! BOI-N9 vec)
          (init-bucket! BOI-N8 vec)
          (init-bucket! BOI-N7 vec)
          (init-bucket! BOI-N6 vec)
          (init-bucket! BOI-N5 vec)
          (init-bucket! BOI-N4 vec)
          (init-bucket! BOI-N3 vec)
          (init-bucket! BOI-N2 vec)
          (init-bucket! BOI-N1 vec)
          (init-bucket! BOI-0 vec)
          (init-bucket! BOI-1 vec)
          (init-bucket! BOI-2 vec)
          (init-bucket! BOI-3 vec)
          (init-bucket! BOI-4 vec)
          (init-bucket! BOI-5 vec)
          (init-bucket! BOI-6 vec)
          (init-bucket! BOI-7 vec)
          (init-bucket! BOI-8 vec)
          (init-bucket! BOI-9 vec)
          (radix-helper!)))))

;; Complexity Analysis: 2(n) * d
;; where d is the number of digits in the largest place of the vector
;; and 2 is the number of linear functions (O(n)) that the function
;; performs on each digit place.

;; Tests using sample expressions for radix-sort
(check-expect (begin
                (radix-sort! vect-1)
                vect-1)
              (vector 2 13 25 61 84))

(check-expect (begin
                (radix-sort! vect-2)
                vect-2)
              (vector 0 0 3 5 8))

(check-expect (begin
                (radix-sort! vect-3)
                vect-3)
              (vector -6 1 2 4 5 6 7 8 9 9))

(check-expect (begin
                (radix-sort! vect-4)
                vect-4)
              (vector -18 -7 2 65 85 123 9026))

(check-expect (begin
                (radix-sort! VR0)
                VR0)
              (vector))

(check-expect (begin
                (radix-sort! VR1)
                V1)
              (vector 3 7 10 11 17))

(check-expect (begin
                (radix-sort! VR2)
                VR2)
              (vector 12 20 22 22 23 27 31 37 44 46 60 60 62 67 74 75 77 80 85 86))

(check-expect (begin
                (radix-sort! VR3)
                VR3)
              (vector 0 1 2 3 4 5 6 7 8 9))

(check-expect (begin
                (radix-sort! VR4)
                VR4)
              (vector 0 1 2 3 4 5 6 7 8 9))

;;-----------------------------------------
;; Empirical Study Code
;;-----------------------------------------

;; natnum (listof ((vectorof number) → (void))) → (void)
;; Purpose: Runs an empirical study timing each sorting algorithm on vectors of increasing size
;; from 1000 up to (factor * 1000), for NUM-RUNS trials each.
;; How: For each factor from 'factor' down to 1, generates a random vector of that length,
;; then times each sorter function on a copy of that vector across NUM-RUNS repititions.
;; Uses local helper 'run-experiements' to run each sorter and record timing.
(define (empirical-study factor lst-of-sorters)
  (local
    [(define NUM-RUNS 5)
     (define V (build-vector (* factor 1000) (λ (i) (random 10000000))))
     ;; (vectorof number) natnum (listof ((vectorof number) → (void)))
     ;; → (void)
     ;; Purpose: Run sorting experiments on a given vector using each sorter in the list, repeating 'runs' times
     ;; How: For each run, calls 'run' which applies each sorter to a fresh copy of the original vector.
     (define (run-experiments V runs sorters)
       (local [;; (listof ((vectorof number)→(void)))→(void)
               ;; Purpose: Runs all sorters on fresh copies of V, printing timing results
               ;; How: For each sorter, make a copy of V (to keep original intact), time the sorting function.
               (define (run sorters)
                 (if (empty? sorters) (void)
                     (local [;; (vectorof number) Purpose: Copy of V to sort
                             (define V1 (build-vector (vector-length V)
                                                      (λ (i) (vector-ref V i))))]
                       (begin
                         (display (format "Sorter ~s: " (add1 (- (length lst-of-sorters)
                                                                 (length sorters)))))
                         (time ((first sorters) V1))
                         (run (rest sorters))))))]
         (if (= runs 0) (void)
             (begin (display (format " RUN ~s\n" (add1 (- NUM-RUNS runs))))
                    (run sorters)
                    (run-experiments V (sub1 runs) sorters)))))]
    (if (= factor 0) (void)
        (begin
          (display (format "Experiments for length ~s \n" (* factor 1000)))
          (run-experiments V NUM-RUNS lst-of-sorters)
          (newline) (newline)
          (empirical-study (sub1 factor) lst-of-sorters)))))

;; Termination Argument
;; The function empirical-study makes a recursive call with the (sub1 factor). Since 'factor'
;; is a natural number, it will eventually reach 0, at which point recursion stops.