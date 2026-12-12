;;;;
;;Common Lisp Financial Calculator Functions.  2026 Stephen R Muir.
;;Developed with SBCL and SlimV on Trisquel GNU/Linux.  
;;The 4 Essential Software Freedoms apply to these utilities.
;;;;

;;;;
;;First the math_utils that are needed for the financial calculator functions are copied.
;;;;
;;This exponentiation function allows exact rational arithmetic to be preserved.
(defun ^ (a b)
  "This is only for +/- integer power.  Use pwr for rational powers."
  (when (< b 0) (setf a (/ a)))
  (do ((bb (abs b) (1- bb)) (ans 1 (* ans a)))
      ((= 0 bb) ans)))
;;Now the general Babylonian Nth Root function
(defun babrt (n x guess delta &optional (showem nil))
  (let ((nm (1- n)) (deltaguess 1) (new guess))
    (do ()
        ((< deltaguess delta) guess)
        (setf new (/ (+ (* nm guess) (/ x (^ guess nm))) n) deltaguess (abs (- guess new)) guess new)
        (when showem (print `(new guess is ,guess))))))
;;The next pwr function uses the babylonian nth root and the integer ^ function 
;  to make a general rational power evaluator.  
(defun pwr (a b)
  (let ((m (numerator b)) (n (denominator b)))
    (unless (= n 1) (setf a (babrt n a 1 1d-8) b m))
    (^ a b)))
;Easily view output from exact rational arithmetic as a decimal
(defun lf (x)
  (coerce x 'long-float))
;The workhorse bisection algorithm
(defun bisect (fxn a b epsilon)
  (let ((u (funcall fxn a)) (w (funcall fxn b)) (v (funcall fxn (/ (+ a b) 2))))
       (do ()                                        ;No (do ) indices needed here
           ((< (abs (- u w)) epsilon) (/ (+ a b) 2)) ;Using the *result-form to specify (do ) output
           (if (< (* u v) 0) 
               (setf b (/ (+ a b) 2) w (funcall fxn b)) 
               (setf a (/ (+ a b) 2) u (funcall fxn a)))
           (setf v (funcall fxn (/ (+ a b) 2))))))
;;This dot product should work for lists that you want to treat as vectors
(defun dot-prod (a b)
  (reduce #'+ (mapcar #'* a b)))
;Numerically evaluate any segment of a geometric series rr^ii+...+rr^jj 
(defun geoseries (ii jj rr)
  (* (^ rr ii) (/ (- 1 (^ rr (+ jj (- ii) 1))) (- 1 rr))))
;;;;
;;Now the actual Financial Calculator components
;;;;
;;Basic annuity solver.   
; Assume all variables but one will be plugged in, and the goal is to solve for the remaining variable
; The style variable sets "annuity-immediate"(pmt at period end) or "annuity-due" (pmt at period beginning)
; The default for style is annuity-immediate, i.e. pmt at end of period
(defun annuity (&key ((:n nn) nil) ((:i ii) nil) (pv nil) (fv nil) (pmt nil) (tpmt 1)) 
  "Whichever input is nil will be solved for."
  (unless ii 
    (when fv (return-from annuity 
      (1- (bisect #'(lambda (x) (- (/ fv pmt) (geoseries (- 1 tpmt) (- nn tpmt) x))) 1025/1024 7/4 1d-8)))) 
    (when pv (return-from annuity
      (1- (/ (bisect #'(lambda (x) (- (/ pv pmt) (geoseries tpmt (+ (1- nn) tpmt) x))) 1/4 1023/1024 1d-8))))))
  (let ((vv (/ (1+ ii))) (dd (/ ii (1+ ii))))
    (unless (or pv fv) (return-from annuity
      (values (* pmt (geoseries tpmt (+ (1- nn) tpmt) vv)) (* pmt (geoseries (- 1 tpmt) (- nn tpmt) (1+ ii))))))
    (unless pmt 
      (when pv (return-from annuity 
        (/ pv (geoseries tpmt (+ (1- nn) tpmt) vv))))
      (when fv (return-from annuity
        (/ fv (geoseries (- 1 tpmt) (- nn tpmt) (1+ ii))))))
    (unless nn (return-from annuity  ;v--Note- this construct dd+dd*ii*tpmt is =dd if tpmt=0, and =ii if tpmt=1
      (/ (log (- 1 (/ (* pv (+ dd (* dd ii tpmt))) pmt))) (log vv))))))
;;This function returns the effective yield rate per period, given inputs for all other relevant bond parameters
(defun bond-yield (&key (f nil) (c nil) (r nil) (n nil) (p nil))
  (unless c (setf c f))
  (let ((a (+ c (* f r))) (b (- c)) (cee (- (+ p (* f r)))) (d p))
    (1- (/ (bisect (lambda (v) (+ (* a (^ v (1+ n))) (* b (^ v n)) (* cee v) d)) .5001 .9999 1d-4)))))
;;This internal rate of return finder takes a list of +/- cash flows (returns list) and corresponding list of times
;  along with an initial guess for the irr rate and optional precision (seems to struggle past 1d-6)
(defun irr (&key ((:returns rlst)) ((:times tlst)) ((:err epsilon) 1d-6))
  (let ((delta (/ 100)) (vv (/ 40 41)) (npvo 0) (npv 0))
    (do ()
        ((< delta epsilon) (1- (/ vv)))
        (let ((dsclst (mapcar (lambda (x) (pwr vv x)) tlst)))
          (setf npv (dot-prod rlst dsclst)))
        (when (< (* npv npvo) 0) (setf delta (/ delta 2)))
        (if (< npv 0)
            (setf vv (+ vv delta))
            (setf vv (- vv delta)))
        (setf npvo npv))))
