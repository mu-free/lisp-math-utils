These files are self-contained suites of Common Lisp functions 
(developed/tested with SBCL) that I've been compelled to write.  
I think they illustrate a lot of good examples of basic Lisp syntax and control structures,
and some of them seem to have ended up being surprisingly useful/practical.  (My opinion FWIW).  
As of the first installment at year end 2026 these two suites are being made bare to the www:  
- **fincalc.lisp**  Emulating some basic functions of a financial calculator.  
              This one may be most noteworthy because it illustrates the Lisp way
              of using 'functions names as data' in applying a bisection function
              to solve for unknown interest/yield rates.  
              Another possibly noteworthy feature for math geeks - I use a from-scratch
              "Babylonian Nth Root" function for computing rational exponents as needed 
              in calculating internal rate of return with fractional times.  
- **number_theory.lisp** - generating primes from scratch, applying a generated prime list to perform
                     a prime factorization, and some related applications.
                     This project was
                     originally motivated by the goal of being able to compute the number theoretic
                     Mobius function, and then using the Lisp 'function name as data' feature
                     to demonstrate the fundamental (lattice-theoretic?) identity that
                     the Mobius function is the convolutional inverse of the constant 1 function,
                     considered over the lattice/partial order of divisibility in the natural numbers.
                     This identity was found scribbled in a pocket-sized spiral notebook in my car,
                     as recollected from a graduate course with the venerable Joseph Kung at UNT.
