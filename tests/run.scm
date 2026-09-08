;;; Unit tests for fusion-arrays.

(import test)
(import fusion-arrays)
(import scheme (chicken base) (chicken condition) srfi-1 srfi-4)

(define (approx= a b #!optional (eps 1e-6))
  (< (abs (- a b)) eps))

(define (list-approx= a b #!optional (eps 1e-6))
  (and (= (length a) (length b))
       (every (lambda (x y) (approx= x y eps)) a b)))

(define (error-message thunk)
  (condition-case (begin (thunk) #f)
    (e () (get-condition-property e 'exn 'message))))

;;;=============================================================================
;;; Construction and core
;;;=============================================================================

(test-group "construction-core"
  (test '(0.0 0.0 0.0) (array->list (make-array 'f64 3 0)))
  (test '(7.0 7.0 7.0) (array->list (make-array 'f64 3 7.0)))
  (test '(1 2 3) (array->list (array-from-list '(1 2 3))))
  (test '(1.0 2.0 3.0) (array->list (array-from-list '(1.0 2.0 3.0))))
  (test 4 (array-size (array-from-list '(1.0 2.0 3.0 4.0))))
  (test 20.0 (array-ref (array-from-list '(10.0 20.0 30.0)) 1))
  (let ((m (array-from-list '(1.0 2.0 3.0))))
    (test '(1.0 2.0 3.0) (array->list (force! m)))
    (test-assert "compute! on materialized array is identity" (eq? m (compute! m)))))

;;;=============================================================================
;;; Arithmetic: binary, scalar, unary
;;;=============================================================================

(test-group "arithmetic"
  (let ((a (array-from-list '(1.0 2.0 3.0 4.0 5.0)))
        (b (array-from-list '(2.0 4.0 6.0 8.0 10.0))))
    (test '(3.0 6.0 9.0 12.0 15.0) (array->list (compute! (array+ a b))))
    (test '(-1.0 -2.0 -3.0 -4.0 -5.0) (array->list (compute! (array- a b))))
    (test '(2.0 8.0 18.0 32.0 50.0) (array->list (compute! (array* a b))))
    (test '(0.5 0.5 0.5 0.5 0.5) (array->list (compute! (array/ a b))))
    (test '(1.0 4.0 9.0 16.0 25.0) (array->list (compute! (array-pow a (array-constant 5 2.0)))))
    (test '(1.0 2.0 3.0 4.0 5.0) (array->list (compute! (array-min a b))))
    (test '(2.0 4.0 6.0 8.0 10.0) (array->list (compute! (array-max a b))))
    (test #t (string? (error-message (lambda () (array+ a (array-from-list '(1.0 2.0)))))))
    (test "Array sizes must match" (error-message (lambda () (array+ a (array-from-list '(1.0 2.0)))))))

  (let ((a (array-from-list '(1.0 2.0 3.0))))
    (test '(2.0 4.0 6.0) (array->list (compute! (array-scale a 2.0))))
    (test '(11.0 12.0 13.0) (array->list (compute! (array-add-scalar a 10.0))))
    (test '(0.0 1.0 2.0) (array->list (compute! (array-sub-scalar a 1.0))))
    (test '(0.5 1.0 1.5) (array->list (compute! (array-div-scalar a 2.0)))))

  (test '(-1.0 -2.0 -3.0 -4.0 -5.0)
        (array->list (compute! (array-negate (array-from-list '(1.0 2.0 3.0 4.0 5.0))))))
  (test '(1.0 2.0 3.0) (array->list (compute! (array-abs (array-from-list '(-1.0 2.0 -3.0))))))
  (test '(2.0 3.0 4.0) (array->list (compute! (array-sqrt (array-from-list '(4.0 9.0 16.0))))))
  (test '(1.0 2.0 -2.0) (array->list (compute! (array-floor (array-from-list '(1.2 2.7 -1.2))))))
  (test '(2.0 3.0 -1.0) (array->list (compute! (array-ceiling (array-from-list '(1.2 2.7 -1.2)))))))

;;;=============================================================================
;;; Comparison and logical operations
;;;=============================================================================

(test-group "comparison-logical"
  (let ((a (array-from-list '(0.0 1.0 0.0 1.0 0.0)))
        (b (array-from-list '(0.0 0.0 1.0 1.0 1.0))))
    (test '(0.0 0.0 0.0 1.0 0.0) (array->list (compute! (array-and a b))))
    (test '(0.0 1.0 1.0 1.0 1.0) (array->list (compute! (array-or a b))))
    (test '(1.0 0.0 1.0 0.0 1.0) (array->list (compute! (array-not a)))))

  (let ((data (array-from-list '(-2.0 -1.0 0.0 1.0 2.0 3.0 4.0 5.0))))
    (test '(0.0 0.0 0.0 1.0 1.0 1.0 1.0 1.0)
          (array->list (compute! (array> data (array-constant 8 0.0)))))
    (test '(1.0 1.0 1.0 1.0 1.0 0.0 0.0 0.0)
          (array->list (compute! (array< data (array-constant 8 3.0)))))))

;;;=============================================================================
;;; Core functional operations
;;;=============================================================================

(test-group "core-functional"
  (test '(1.0 4.0 9.0 16.0 25.0)
        (array->list (compute! (array-map (lambda (x) (* x x)) (array-from-list '(1.0 2.0 3.0 4.0 5.0))))))

  (test 15.0 (compute! (array-reduce 'sum (array-from-list '(1.0 2.0 3.0 4.0 5.0)))))
  (test 6.0 (compute! (array-reduce 'mean (array-from-list '(2.0 4.0 6.0 8.0 10.0)))))
  (test '(3.0 2.0 1.0)
        (compute! (array-reduce 'fold (array-from-list '(1.0 2.0 3.0)) (list cons '()))))

  (test '(2.0 3.0 4.0) (array->list (compute! (array-slice (array-from-list '(1.0 2.0 3.0 4.0 5.0)) 1 4))))
  (test '(2.0 6.0 10.0) (array->list (compute! (array-slice (array-from-list '(2.0 4.0 6.0 8.0 10.0)) 0 5 2))))

  (test '(1.0 2.0 3.0 4.0 5.0)
        (array->list (compute! (array-concat (array-from-list '(1.0 2.0)) (array-from-list '(3.0 4.0 5.0))))))

  (test '(85.5 92.0 95.5 88.0 96.5 91.0 87.5)
        (array->list (array-filter (lambda (x) (>= x 85.0))
                                    (array-from-list '(85.5 92.0 78.5 95.5 88.0 72.0 96.5 83.5 91.0 87.5)))))

  (test '(11.0 22.0 33.0)
        (array->list (compute! (array-zip + (array-from-list '(1.0 2.0 3.0)) (array-from-list '(10.0 20.0 30.0))))))

  (test '(1.0 2.0 3.0) (array->list (compute! (array-take (array-from-list '(1.0 2.0 3.0 4.0 5.0)) 3))))
  (test '(4.0 5.0) (array->list (compute! (array-drop (array-from-list '(1.0 2.0 3.0 4.0 5.0)) 3))))

  (test '(0.0 0.0 3.0)
        (array->list (compute! (array-diff (array-from-list '(1.0 2.0 4.0 6.0 8.0)) 2))))

  (test '(0.0 1.0 3.0 6.0) (array->list (array-cumsum (array-from-list '(1.0 2.0 3.0 4.0)))))

  (let ((a5 (array-from-list '(1.0 2.0 3.0 4.0 5.0))))
    (test-assert "every? true case" (array-every? (lambda (x) (> x 0)) a5))
    (test-assert "every? false case" (not (array-every? (lambda (x) (> x 3)) a5)))
    (test-assert "any? true case" (array-any? (lambda (x) (> x 4)) a5))
    (test-assert "any? false case" (not (array-any? (lambda (x) (> x 10)) a5)))
    (test 2.0 (array-count (lambda (x) (> x 3)) a5))
    (test '(3 4) (array->list (array-where (lambda (x) (> x 3)) a5))))

  (test '(40.0 10.0 30.0)
        (array->list (array-select (array-from-list '(10.0 20.0 30.0 40.0)) '(3 0 2))))

  (test '(1.0 2.0 3.0 4.0)
        (array->list (array-unique (array-from-list '(1.0 2.0 2.0 3.0 1.0 4.0)))))

  (let ((groups (array-group-by (lambda (x) (if (even? (inexact->exact x)) 'even 'odd))
                                 (array-from-list '(1.0 2.0 3.0 4.0 5.0 6.0)))))
    (test '(1.0 3.0 5.0) (array->list (cdr (assq 'odd groups))))
    (test '(2.0 4.0 6.0) (array->list (cdr (assq 'even groups))))))

;;;=============================================================================
;;; Statistics
;;;=============================================================================

(test-group "statistics"
  (let ((a5 (array-from-list '(1.0 2.0 3.0 4.0 5.0))))
    (test 15.0 (array-sum a5))
    (test 3.0 (array-mean a5))
    (test 2.5 (array-var a5))
    (test-assert "std matches sqrt(var)" (approx= (array-std a5) (sqrt 2.5)))
    (test 1.0 (array-min-val a5))
    (test 5.0 (array-max-val a5))
    (test "Not enough data points for variance"
          (error-message (lambda () (array-var (array-from-list '(5.0)) 1))))))

;;;=============================================================================
;;; Moving-window operations (centered window, same size as input)
;;;=============================================================================

(test-group "moving-window"
  (let ((mm (array-from-list '(3.0 1.0 4.0 1.0 5.0 9.0 2.0 6.0))))
    (test 8 (array-size (array-moving-average mm 3)))
    (test 8 (array-size (array-moving-std mm 3)))
    (test '(1.0 1.0 1.0 1.0 1.0 2.0 2.0 2.0) (array->list (compute! (array-moving-min mm 3))))
    (test '(3.0 4.0 4.0 5.0 9.0 9.0 9.0 6.0) (array->list (compute! (array-moving-max mm 3))))))

;;;=============================================================================
;;; Signal processing
;;;=============================================================================

(test-group "signal-processing"
  (let ((sig (array-from-list '(1.0 2.0 3.0 4.0)))
        (ker (array-from-list '(1.0 0.5))))
    (test '(2.0 3.5 5.0) (array->list (compute! (array-convolve sig ker 'valid))))
    (test '(0.5 2.0 3.5 5.0) (array->list (compute! (array-convolve sig ker 'same))))
    (test '(2.0 3.5 5.0 4.0 0.0) (array->list (compute! (array-convolve sig ker 'full)))))

  (let ((gf (compute! (array-gaussian-filter (array-from-list '(0.0 0.0 0.0 10.0 0.0 0.0 0.0)) 1.0))))
    (test 7 (array-size gf))
    (test-assert "gaussian filter peak is at the impulse location" (= 3 (list-index (lambda (x) (= x (apply max (array->list gf)))) (array->list gf)))))

  (let ((c1 (array-from-list '(1.0 2.0 3.0)))
        (c2 (array-from-list '(0.0 1.0 0.5))))
    (test '(2.5 4.0 1.5 0.0 0.0) (array->list (compute! (array-correlate c1 c2 'full))))
    (test '(10.0 12.0 9.0 0.0 0.0) (array->list (compute! (array-autocorrelation c1)))))

  (test '(0.0 0.5 2.0) (array->list (compute! (array-integrate (array-from-list '(0.0 1.0 2.0 3.0)) 1.0))))

  (let ((sig (array-from-list '(1.0 2.0 3.0 4.0))))
    (let-values (((re im) (array-fft sig)))
      (test 4 (array-size re))
      (let-values (((rre rim) (array-ifft re im)))
        (test-assert "ifft(fft(x)) round-trips the real part"
                     (list-approx= '(1.0 2.0 3.0 4.0) (array->list rre)))
        (test-assert "ifft(fft(x)) round-trips a near-zero imaginary part"
                     (list-approx= '(0.0 0.0 0.0 0.0) (array->list rim) 1e-9)))))

  (test "array-fft: input size must be a power of 2"
        (error-message (lambda () (array-fft (array-from-list '(1.0 2.0 3.0)))))))

;;;=============================================================================
;;; Utilities
;;;=============================================================================

(test-group "utilities"
  (test '(4.0 6.0 8.0)
        (array->list (compute! (array-pipeline (array-from-list '(1.0 2.0 3.0 4.0 5.0))
                                                (array-map* (lambda (x) (* x 2)))
                                                (array-slice 1 4)))))

  (test '(-2.0 -1.0 0.0 1.0 2.0) (array->list (array-linspace -2.0 2.0 5)))

  (let ((r1 (array->list (array-random-normal 5 0.0 1.0 42)))
        (r2 (array->list (array-random-normal 5 0.0 1.0 42))))
    (test-assert "same seed gives reproducible array-random-normal output" (equal? r1 r2)))

  (let-values (((xx yy) (array-meshgrid (array-from-list '(1.0 2.0)) (array-from-list '(10.0 20.0 30.0)))))
    (test '(1.0 2.0 1.0 2.0 1.0 2.0) (array->list xx))
    (test '(10.0 10.0 20.0 20.0 30.0 30.0) (array->list yy)))

  (test '(0.0 0.0 0.0) (array->list (array-zeros 3)))
  (test '(1.0 1.0 1.0) (array->list (array-ones 3)))
  (test '(5.0 5.0 5.0) (array->list (array-constant 3 5.0)))
  (test '(1.0 3.0 5.0 7.0) (array->list (array-range 4 1 2 'f64))))

;;;=============================================================================
;;; Performance and debugging helpers
;;;=============================================================================

(test-group "debugging"
  (let* ((a (array-from-list '(1.0 2.0 3.0)))
         (b (array-from-list '(4.0 5.0 6.0)))
         (expr (array+ (array* a b) a)))
    (test 5 (array-complexity expr))
    (test-assert "fusion-plan returns a plan for an unmaterialized expression" (pair? (fusion-plan expr)))
    (test-assert "fusion-plan of a materialized array is tagged 'materialized" (eq? 'materialized (car (fusion-plan a))))))

(test-exit)
