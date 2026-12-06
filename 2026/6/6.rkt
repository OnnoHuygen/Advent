#lang racket

(define testlines (file->lines "test_input"))
(define testlines2 (file->lines "test_input2"))
(define lines (file->lines "input"))

;; Several possibilities for doing this.
;; - Build a graph showing connectivities,
;;   then remove from the graph recursively all edge nodes until
;;   only one node is left
;; - Do some recursive shortest path algorithm to the edge.
;;   I think this is actually easiest. You just need to
;;   check how many nodes neighbors are connected to.
;; - Assign actual positions to the nodes, identify corners and move
;;   L/2 to the right and L/2 down
;; - Build adjacency matrix, remove cols and rows of edges recursively

(define (quicksort alist)
  (cond
    [(empty? alist) empty]
    [else (let ([piv (first alist)]
                [rst (rest alist)])
            (append (quicksort (filter (lambda (el) (< el piv)) rst))
                    (list piv)
                    (quicksort (filter (lambda (el) (> el piv)) rst))))]))

;; only works for sorted lists without any duplicates.
(define (merge-sorted-lists alist1 alist2)
  (cond
    [(empty? alist1) alist2]
    [(empty? alist2) alist1]
    [(< (first alist1) (first alist2))
     (cons (first alist1) (merge-sorted-lists (rest alist1) alist2))]
    [(< (first alist2) (first alist1))
     (cons (first alist2) (merge-sorted-lists alist1 (rest alist2)))]
    [else (cons (first alist1) (merge-sorted-lists (rest alist1) (rest alist2)))]))

;; again assumes sorted lists without duplicates
(define (list-subtract alist1 alist2);; subtracts alist2 from alist1
  (cond
    [(empty? alist2) alist1]
    [(empty? alist1) empty]
    [(< (first alist1) (first alist2))
     (cons (first alist1) (list-subtract (rest alist1) alist2))]
    [(> (first alist1) (first alist2))
     (list-subtract alist1 (rest alist2))]
    [else (list-subtract (rest alist1) (rest alist2))]))

;; going for option 2
(define (create-graph lines)
  (local ((define (add-reverse-connections node connections resulthash)
            (cond
              [(empty? connections) resulthash]
              [(hash-has-key? resulthash (first connections))
               (add-reverse-connections node (rest connections)
                                        (hash-set resulthash (first connections)
                                                  (merge-sorted-lists (hash-ref resulthash (first connections)) (list node))))]
              [else (add-reverse-connections node (rest connections)
                                             (hash-set resulthash (first connections) (list node)))]))
          (define (add-connections node connections resulthash)
            (cond
              [(not (hash-has-key? resulthash node)) (hash-set resulthash node (quicksort connections))]
              [else (hash-set resulthash node (merge-sorted-lists (hash-ref resulthash node) (quicksort connections)))]))
          (define (create-graph lines resulthash)
            (cond
              [(empty? lines) resulthash]
              [else (let* ([split (string-split (first lines) "-")]
                           [node (string->number (first split))]
                           [connections (map string->number (string-split (first (rest split)) ","))])
                      (create-graph (rest lines) (add-reverse-connections node connections (add-connections node connections resulthash))))])))
    (create-graph lines (make-immutable-hash))))

;; dijkstra's shortest path
;; (define (distance-to-edge node graph)
;;   (local ((define (distance-to-edge node graph skiplist)
;;             (cond
;;               [(< (length (hash-ref graph node)) 4) 0]
;;               [else (let* ([new-nodes (list-subtract (hash-ref graph node) skiplist)]
;;                            [new-skiplist (merge-sorted-lists skiplist (merge-sorted-lists new-nodes (list node)))])
;;                       (foldr min 4 (map (lambda (el) (+ 1 (distance-to-edge el graph new-skiplist)))
;;                                         new-nodes)))])))
;;     (distance-to-edge node graph empty)))

;; Maybe not the best idea as computing this scales quadratically

;; Better idea:
;; just create a distance hash
(define (dist-hash graph)
  (local ((define (dist-hash graph current-distance nodes already-visited resulthash)
            (cond
              [(empty? nodes) resulthash]
              [else
               (let ([new-nodes (list-subtract (foldr merge-sorted-lists empty
                                                      (map (lambda (el) (hash-ref graph el)) nodes))
                                               already-visited)])
                 
                 (dist-hash graph (+ current-distance 1)
                            new-nodes
                            (merge-sorted-lists already-visited new-nodes)
                            (hash-set resulthash current-distance nodes)))])))
    (let ([edge-nodes (quicksort (filter (lambda (el) (< (length (hash-ref graph el)) 4))
                                         (hash-keys graph)))])
      (dist-hash graph 0 edge-nodes edge-nodes (make-immutable-hash)))))

(define testanswer (first (let* ([testgraph (create-graph testlines)]
                                 [dist (dist-hash testgraph)])
                            (hash-ref dist (foldr max 0 (hash-keys dist))))))

(define answer (first (let* ([graph (create-graph lines)]
                             [dist (dist-hash graph)])
                        (hash-ref dist (foldr max 0 (hash-keys dist))))))
;; ------ Part two ---------
;; Ah they require that we assign positions to the nodes anyway...
;; We might still be able to use the distance hash we created previously.
;; The distance hash essentially breaks the square up into rings of constant distance to the edge.
(define (get-distance dist-hash node)
  (local ((define (element? el sorted-list)
            (cond
              [(empty? sorted-list) false]
              [(= el (first sorted-list)) true]
              [(> (first sorted-list) el) false]
              [else (element? el (rest sorted-list))]))
          (define (get-distance dist-hash node d)
            (cond
              [(element? node (hash-ref dist-hash d)) d]
              [else (get-distance dist-hash node (+ d 1))])))
    (get-distance dist-hash node 0)))

;; Node 1 and 3 are in the same ring actually. This uniquely pins the ring with distance 4 to the coordinate grid
;; Node 4 is positioned 5 to the right and 9 down from node 1. Hence, there should be a connection
;; Then the top left corner of the grid has to be at (36,26)

;; The square grid clearly is 41x41 (since the distance from the middle node to the edge is 20).
;; Should we do this the systematic way?
;; yes probably, we might need the functions for later exercises.


;; Make an empty coordinate grid
(define (make-coordinate-hash size x-init y-init); init coord top left.
  (local ((define (make-line size yval x-init resulthash)
            (hash-set resulthash yval (foldl (lambda (e1 e2) (hash-set e2 e1 false))
                                             (make-immutable-hash)
                                             (range x-init (+ x-init size)))))
          (define (make-coordinate-hash size x-init y-init counter resulthash)
            (cond
              [(= counter size) resulthash]
              [else (make-coordinate-hash size x-init y-init (+ counter 1)
                                          (make-line size (+ y-init counter) x-init resulthash))])))
    (make-coordinate-hash size x-init y-init 0 (make-immutable-hash))))

(define (is-element? el alist)
  (cond
    [(empty? alist) false]
    [(= el (first alist)) true]
    [else (is-element? el (rest alist))]))

;; follow-ring: returns ring ordered by how they are the grid.
(define (order-ring ring graph)
  (local ((define (follow id target ring previous graph)
            (cond
              [(= id target) empty]
              [else (let ([new-id (first (filter (lambda (el) (is-element? el ring))
                                                 (list-subtract (hash-ref graph id) (list previous))))])
                      (cons
                       id
                       (follow new-id target ring id graph)))]))
          (define (follow-both initial-id target ring graph)
            (let* ([options (filter (lambda (el) (is-element? el ring))
                                    (hash-ref graph initial-id))]
                   [path1 (follow (first options) target ring initial-id graph)]
                   [path2 (follow (first (rest options)) target ring initial-id graph)])
              (append (list initial-id) path1 (list target) (reverse path2)))))
    (cond
      [(empty? (rest ring)) ring]
      [else (follow-both (first ring) (first (rest ring)) ring graph)])))

;; Check if the ring is reversed or not
(define (pin-ring ordered-ring p1 p2)
  (local ((define (correct-order? ring p1 p2)
            (cond
              [(= (first ring) p1) true]
              [(= (first ring) p2) false]
              [else (correct-order? (rest ring) p1 p2)]))
          (define (pin-ring ring p1 p2)
            (cond
              [(correct-order? ring p1 p2) ring]
              [else (reverse ring)])))
    (pin-ring ordered-ring p1 p2)))

(define (pin-ring-adjacent ordered-ring pin adjacent)
  (local ((define (correct-order? ring pin adjacent)
            (cond
              [(or (empty? ring) (empty? (rest ring)))
               true]
              [(and (= (first ring) pin)
                    (= (first (rest ring)) adjacent)) true]
              [(= (first ring) pin) false]
              [else (correct-order? (rest ring) pin adjacent)])))
    (cond
      [(correct-order? ordered-ring pin adjacent)
       ordered-ring]
      [else (reverse ordered-ring)])))

(define (cycle-to ring val) ;; cycle to start with specific id
  (cond
    [(= (first ring) val) ring]
    [else (cycle-to (append (rest ring) (list (first ring))) val)]))

(define (nth alist n)
  (cond
    [(= 0 n) (first alist)]
    [else (nth (rest alist) (- n 1))]))

(define testgraph (create-graph testlines2))
(define testdist (dist-hash testgraph))
(define graph (create-graph lines))
(define dist (dist-hash graph))

;; The 1 is 10th from the right on top of the ring (from given coordinates 1 and 3).
;; The ring with distance 4 to edge has total size 4*32
;; Thus the top-middle should be seven steps away following the ring.
(define pins-ring-4
  (let* ([por (pin-ring (order-ring (hash-ref dist 4) graph) 1 3)]
         [p1 (nth (reverse (cycle-to por 1)) 6)]
         [p2 (nth (reverse (cycle-to por 1)) 5)])
    (list p1 p2)))
;; these two pins denote the center top point and the right adjacent point and can be used to fit the ring.


;; This then corresponds to coordinates (40,30)
(define second-pin (first (rest (pin-ring (order-ring (hash-ref dist 4) graph) 1 3))))

(define (get-ring-pins graph distance-hash centerpin-id centerpin-x centerpin-y centerpin-dist centerpin-adjacent)
  (local ((define (get-new-pins graph distance-hash pin-id pin-x pin-y new-distance resulthash direction pin-adjacent)
            (cond
              [(or (< new-distance 0)
                   (> new-distance (foldl max 0 (hash-keys distance-hash)))) resulthash]
              [(= new-distance (foldr max 0 (hash-keys distance-hash)))
               (let* ([new-pin (first (filter (lambda (el) (is-element? el (hash-ref graph pin-id)))
                                                   (hash-ref distance-hash new-distance)))])
                      (get-new-pins graph distance-hash
                                      new-pin pin-x (direction pin-y 1) (direction new-distance 1)
                                      (hash-set resulthash new-pin (list pin-x (direction pin-y 1) new-distance new-pin)) direction new-pin))]
              [else (let* ([new-pin (first (filter (lambda (el) (is-element? el (hash-ref graph pin-id)))
                                                   (hash-ref distance-hash new-distance)))]
                           [new-pin-adjacent
                            (first (filter (lambda (el) (is-element? el (hash-ref graph pin-adjacent)))
                                                   (hash-ref distance-hash new-distance)))])
                      (get-new-pins graph distance-hash
                                      new-pin pin-x (direction pin-y 1) (direction new-distance 1)
                                      (hash-set resulthash new-pin (list pin-x (direction pin-y 1) new-distance new-pin-adjacent)) direction new-pin-adjacent))])))
    (get-new-pins graph distance-hash centerpin-id centerpin-x centerpin-y (- centerpin-dist 1)
                  (get-new-pins graph distance-hash centerpin-id centerpin-x centerpin-y (+ centerpin-dist 1)
                                (hash-set (make-immutable-hash) centerpin-id (list centerpin-x centerpin-y centerpin-dist centerpin-adjacent)) + centerpin-adjacent)
                  - centerpin-adjacent)))

(define pins (get-ring-pins graph dist (first pins-ring-4) 40 30 4 (first (rest pins-ring-4))))

(define (add-ordered-ring ordered-ring pin-id pin-x pin-y coordinate-hash)
  (local ((define (add-ordered-ring ordered-ring x y coordinate-hash ring-size counter)
            (cond
              [(empty? ordered-ring) coordinate-hash]
              [(or (< counter (/ ring-size 8)) ;; moving east
                   (>= counter (* 7 (/ ring-size 8))))
               (add-ordered-ring (rest ordered-ring) (+ x 1) y
                                 (hash-set coordinate-hash y
                                           (hash-set (hash-ref coordinate-hash y) x (first ordered-ring)))
                                 ring-size (+ counter 1))]
              [(< counter (+ (/ ring-size 8) (/ ring-size 4))); moving south
               (add-ordered-ring (rest ordered-ring) x (+ y 1)
                                 (hash-set coordinate-hash y
                                           (hash-set (hash-ref coordinate-hash y) x (first ordered-ring)))
                                 ring-size (+ counter 1))]
              [(< counter (+ (/ ring-size 8) (* 2 (/ ring-size 4)))); moving west
               (add-ordered-ring (rest ordered-ring) (- x 1) y
                                 (hash-set coordinate-hash y
                                           (hash-set (hash-ref coordinate-hash y) x (first ordered-ring)))
                                 ring-size (+ counter 1))]
              [(< counter (+ (/ ring-size 8) (* 3 (/ ring-size 4)))); moving north
               (add-ordered-ring (rest ordered-ring) x (- y 1)
                                 (hash-set coordinate-hash y
                                           (hash-set (hash-ref coordinate-hash y) x (first ordered-ring)))
                                 ring-size (+ counter 1))])))
    (add-ordered-ring (cycle-to ordered-ring pin-id) pin-x pin-y coordinate-hash (length ordered-ring) 0)))

(define (fill-coordinates dist-hash coordinate-hash graph pinhash)
  (local ((define (fill-coordinates dist-hash coordinate-hash graph pins pinhash)
            (cond
              [(empty? pins) coordinate-hash]
              [else (let* ([newpin (hash-ref pinhash (first pins))]; newpin is a list
                           [newx (first newpin)]
                           [newy (first (rest newpin))]
                           [newdist (first (rest (rest newpin)))]
                           [newadjacent (first (rest (rest (rest newpin))))])
                      (fill-coordinates dist-hash
                                        (add-ordered-ring (pin-ring-adjacent (order-ring (hash-ref dist-hash newdist) graph) (first pins) newadjacent)
                                                          (first pins) newx newy coordinate-hash)
                                        graph (rest pins) pinhash))])))
    (fill-coordinates dist-hash coordinate-hash graph (hash-keys pinhash) pinhash)))

(define testcoordinates (make-coordinate-hash 5 10 10))
(define coordinates (make-coordinate-hash 41 20 26))
(define testpins (get-ring-pins testgraph testdist 8 12 11 1 9))

(define filled-coordinates (fill-coordinates dist coordinates graph pins))
(define test-filled (fill-coordinates testdist testcoordinates testgraph testpins))

(define (get-coordinate-of-id coordinate-sys id)
  (local ((define (get-min alist)
            (cond
              [(empty? alist) empty]
              [else (foldr min (first alist) (rest alist))]))
          (define (get-coordinate-of-id coordinate-sys id x y xmax ymax)
            (cond
              [(> y ymax) false]
              [(> x xmax) (get-coordinate-of-id coordinate-sys id (get-min (hash-keys (hash-ref coordinate-sys (first (hash-keys coordinate-sys)))))
                                                (+ y 1) xmax ymax)]
              [(= (hash-ref (hash-ref coordinate-sys y) x) id) (list x y)]
              [else (get-coordinate-of-id coordinate-sys id (+ x 1) y xmax ymax)])))
    (let ([xcoords (hash-keys (hash-ref coordinate-sys (first (hash-keys coordinate-sys))))]
          [ycoords (hash-keys coordinate-sys)])
      (get-coordinate-of-id coordinate-sys id
                            (foldl min (first xcoords) (rest xcoords))
                            (foldl min (first ycoords) (rest ycoords))
                            (foldl max (first xcoords) (rest xcoords))
                            (foldl max (first ycoords) (rest ycoords))
                            ))))
(define answer2 (get-coordinate-of-id filled-coordinates 2026))
