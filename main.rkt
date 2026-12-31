#lang racket

(require csv-reading)
(require plot)

(define EarthRadius 6371000.0)

(define gps-data
  (call-with-input-file "CSV/13153001.CSV" csv->list))

(define (extract-points gps-list)
  (map (lambda (row)
         (list
         (string->number (substring (list-ref row 4) 0 10))
         (string->number (substring (list-ref row 5) 0 10))
         (string->number (list-ref row 6))))
       (cdr gps-list)
       )
  )

(define (PtoP-Length point1 point2)
  (let*(
       [dla (degrees->radians ((first point1) . - . (first point2)))]
       [dlo (degrees->radians ((second point1) . - . (second point2)))]
       [fp1 (degrees->radians (first point1))]
       [fp2 (degrees->radians (first point2))]
       [a ((sqr (sin (/ dla 2))) . + . (((cos fp1) . * . (cos fp2)) . * . (sqr (sin (/ dlo 2)))) )]
       [b (2 . * . (atan (sqrt a) (sqrt (1 . - . a))))]
       )
    (EarthRadius . * . b)
    )
  )

(define (sections listOfPoints newList acc)
  (match listOfPoints
    ['() newList]
    [_ (sections (cdr listOfPoints)
                 (append newList (list (append (list-ref listOfPoints 0)
                                         (list (+ (list-ref (list-ref listOfPoints 0) 3) acc))
                                         )))
                 (acc . + . (list-ref (list-ref listOfPoints 0) 3) ))]
      )
  )

(define (computeSectionsAndFilter data)
  (let*
      ([list1 (extract-points data)]
       [list2 (append (cdr list1) '((0 0 0)))]
       [listl1 (map PtoP-Length list1 list2)]
       [listl2 (cons 0 (drop-right listl1 1))]
       [listMerged (map (lambda (point l) (append point (list l))) list1 listl2 )]
       [savedFirst (first listMerged)]
       [listFiltered (filter (lambda (row) (if (= (list-ref row 3) 0) #f #t)) listMerged)]
       [listFixed (cons savedFirst listFiltered)])
    (sections listFixed '() 0)
    ))

(let*
    ([data (computeSectionsAndFilter gps-data)]
     [profile (map (lambda (row) (list (list-ref row 4) (list-ref row 2))) data)]
     [path (map (lambda (row) (list (list-ref row 1) (list-ref row 0))) data)])
  (plot-new-window? #t)
  (plot (lines profile))
  (plot (lines path)))



