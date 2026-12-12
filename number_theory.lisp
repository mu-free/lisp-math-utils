;;;;
;;Common Lisp Number Theory Utility Functions.  2025-2026 Stephen R. Muir.  
;;Developed with SBCL and SlimV on Trisquel GNU/Linux.  The 4 Essential Software Freedoms apply to these functions.
;;;;

;;;;
;;The core math_utils that are used/useful with the number theory functions
;;;;
;The babylonian square root never goes out of style, and comes in handy when you least expect it.
(defun sq (x) (* x x))
(defun babsqrt (n guess epsilon &optional (show-steps nil))
  "Perform the babylonian square root algorithm to find (sqrt n) until |guess^2-n|<epsilon. 
   With rational inputs, you'll get exact rational outputs.
   The last input show-steps is a t/nil specifying whether you want the steps printed to the repl terminal."
  (do () 
      ((< (abs (- (sq guess) n)) epsilon))
      (setf guess (/ (+ guess (/ n guess)) 2))
      (when show-steps (print `(new guess is ,guess))))
  (return-from babsqrt guess))
;This homemade exponentiation is used in the mobius function
(defun ^ (a b)
  "This is only for +/- integer power"
  (if (= b 0) 1
      (let ((bb (abs b)))
        (unless (= bb b) (setf a (/ a)))
        (do ((ii 1 (1+ ii)) (answer a (* answer a))) 
            ((= ii bb) answer)))))
(defun factorial (n &optional (stop 1))
  (do ((nn n (1- nn)) (acc 1 (* acc nn)))
      ((= nn stop) acc)))
;;Fibonacci, an iteration (non-recursion) form
(defun fibonum (n)
  (if (< n 2) n
    (let ((a 0) (b 1) (c 1)) 
      (dotimes (ii (- n 2))
        (setf a b b c c (+ a b)))
       c)))
;;Enough with the Fibonacci already! How about the TRI-bonacci numbers?
(defun tribonum (n)
  (if (< n 2) 0
      (if (= n 2) 1
          (let ((a 0) (b 0) (c 1) (d 1))
            (dotimes (ii (- n 3))
              (setf a b b c c d d (+ a b c)))
            d))))
(defun lf (x)
  (coerce x 'long-float))
;;This dot product should work for lists that you want to treat as vectors
(defun dot-prod (a b)
  (reduce #'+ (mapcar #'* a b)))
;;;;
;;Number theory, Mobius inversion, recursion
;;;;
;;First, a function to produce the list of all divisors of a given natural number.
;  Making full use of the robustness of (do ) indexing, 
;  we can easily construct a list of divisors 
;  with the divisor list itself as one of the indexing parameters 
;  and no body at all in the do loop!
(defun div-list (nbr) 
  (do ((a 2 (1+ a)) (dvlst (list 1) (if (zerop (mod nbr a)) (cons a dvlst) dvlst)))
      ((> a nbr) dvlst)))
;;Next, a function to perform the divisibility ordering convolution, 
;  with input functions done as 'key inputs' (with internal names just for fun / demonstration)
;  and default functions f(x)=x and g(x)=1, 
;  i.e. by default it just sums over the divisors
(defun div-conv (nbr &key ((:f eff) (lambda (x) x)) ((:g gee) (lambda (x) (declare (ignore x)) 1)))
  (let ((dd (div-list nbr)))
    (dot-prod (mapcar eff (reverse dd)) (mapcar gee dd))))
;;Next, what it sounds like - 
;  Note if building off an inlist, it must be a full initial segment of primes in descending order, e.g.
;CL-USER>(gen-primes 1000 '(7 5 3 2))
;  However, it is now fixed to cover all weird small numbers cases with or without an inlist
(defun gen-primes (numnew &optional (inlist (list 2) inlist-supplied-p))
  (unless (cdr inlist) 
    (unless inlist-supplied-p (setf numnew (1- numnew)))
    (when (> numnew 0) (setf numnew (1- numnew) inlist '(3 2))))
  (do ((newtry (+ 2 (car inlist)) (+ 2 newtry)) (ctr 0 (1+ ctr)))
      ((= ctr numnew) inlist)
      (let ((cutoff (sqrt newtry)) (lst (reverse inlist)) (flag nil))
        (unless (do ((ii 1 (1+ ii)))
                    ((or flag (> (elt lst ii) cutoff)) flag)
                    (when (zerop (mod newtry (elt lst ii))) (setf flag t ctr (1- ctr))))
          (setf inlist (cons newtry inlist))))))
;;Next, this function does the step of stripping out all copies of a given prime factor, 
;  to be used by fta for prime factorization
(defun div-out-fac (nbr prm)
  (do ((ctr 0 (1+ ctr)))
      ((> (mod nbr prm) 0) (values ctr nbr))
      (setf nbr (/ nbr prm))))
;;The next function witnesses the Fundamental Theorem of Arithmetic; 
;  i.e. it obtains the prime factorization in the form of an exponent list
;  Note that it may run for a long time if the input nbr has very large prime factors
;  e.g. about a minute to find 514229 as a prime factor
(defun fta (nbr)
  (let ((epnlst (list)) (workingprimes '(2)))
    (do ()
        ((= 1 nbr) epnlst)
        (multiple-value-bind (nn quot) (div-out-fac nbr (car workingprimes))
          (setf epnlst (cons nn epnlst) nbr quot))
        (setf workingprimes (gen-primes 1 workingprimes)))))
;;The next function is the inverse of fta, considered as an isomorphism 
;  from the semigroup of natural numbers endowed with multiplication 
;  to the semigroup of nonnegative vectors of finite support in N^N with endowed with vector addition.
(defun prime-exp-lst-2-nat-num (pelst &optional (primeslst (list ) primessupplied-p))
  (unless primessupplied-p (setf primeslst (gen-primes (length pelst))))
  (let ((ans 1)) 
    (dolist (pp pelst)
      (setf ans (* ans (^ (pop primeslst) pp))))
    ans))
;;Next is just a human readable FTA output, showing the list of primes paired with respective exponents
(defun prime-facs (nbr)
  (let ((epnlst (fta nbr)) (pfs (list )))
    (let ((nn (length epnlst)))
      (let ((pmns (gen-primes nn)))
        (dotimes (ii nn) 
          (when (> (elt epnlst ii) 0) 
           (setf pfs (cons (list (elt pmns ii) (elt epnlst ii)) pfs))))) )
    pfs))
;;Finally, we can use the output of fta to compute the number theoretic Mobius function 
(defun mobius (nbr)
  (let ((epnlst (fta nbr)) (mm 1))
   (do ((ii 0 (1+ ii)))                  
       ((or (> mm 1) (= ii (length epnlst))))
       (setf mm (max mm (elt epnlst ii))))
   (if (> mm 1) 0
       (^ -1 (reduce #'+ epnlst)))))
;Here's an example of the mobius function as the convolutional inverse of the 1 function
; Notice in the lambda function the default value of gee will be used (all=1),
; convolved with the squaring function eff, and since 1 commutes with any function in convolution
; it doesn't matter if it was the eff or the gee, on the inner layer
;    CL-USER> (div-conv 60 :f #'mobius :g #'(lambda (x) (div-conv x :f #'sq)))
;;The number theoretic lattice operations -
;  Note - basing the gcd on a full prime factorization is no doubt going to be much slower
;  than applying the Euclidean algorithm for numbers with big prime factors.
(defun pfgcd (a b)
  (let ((pea (reverse (fta a))) (peb (reverse (fta b))))
    (let ((minlen (min (length pea) (length peb))) (minpe (list )))
      (dotimes (ii minlen) 
        (setf minpe (cons (min (pop pea) (pop peb)) minpe)))
      (prime-exp-lst-2-nat-num minpe))))
(defun pflcm (a b)
  (let ((pea (fta a)) (peb (fta b)))
    (let ((minlen (min (length pea) (length peb)))
          (maxlen (max (length pea) (length peb))) 
          (maxpe (list )))
      (when (> maxlen minlen)
        (if (= (length pea) minlen) 
            (dotimes (ii (- maxlen minlen)) (setf pea (cons 0 pea)))
            (dotimes (ii (- maxlen minlen)) (setf peb (cons 0 peb)))))
      (dotimes (ii maxlen)
        (setf maxpe (cons (max (pop pea) (pop peb)) maxpe))) 
      (prime-exp-lst-2-nat-num (reverse maxpe)))))
