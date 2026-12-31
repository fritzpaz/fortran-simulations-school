*************************************************************************
* This program solves the following differential equation:
* y'+2y = x^3 * e^(-2x) where y(0) = 1
* Written by: F. Stapfer Paz
* CMS 495 - Dr. Fuse
* March 1st, 2021

* Credits:
* Input error catching from : https://stackoverflow.com/questions/12145774/prevent-fortran-from-closing-when-a-character-is-inputed-instead-of-a-number
*************************************************************************
       PROGRAM deSolve   

*      Using algebra, we can re-write the equation as
*      y' = x^3 * e^(-2x) - 2y
*      y(0) = 1
*      We will use Euler's method to solve this

* declaring variables
       CHARACTER :: exit
       REAL :: h, y, x
       INTEGER :: n, iostat, error

* initializing x and y (given in problem)
       x = 0.0
       y = 1.0

* print introduction to program
       WRITE(*,*) 'Welcome!'
       WRITE(*,*) 'This program will give you the solution to:'
       WRITE(*,*) 'y'' + 2y = (x^3)(e^(-2x))'
       WRITE(*,*) 'Where y(0) = 1'
       WRITE(*,*) ''
       CALL sleep(1)

* get h from user
10     WRITE(*,*) 'What value of h do you wish to use? (h)'
       x = 0.0
       y = 1.0
       READ(*,*,iostat=error) h
       IF(error.NE.0) THEN
              WRITE(*,*)'You''ve entered an incorrect value. Try again'
              GOTO 10
       ENDIF

* get n from user
       WRITE(*,*) 'How many terms of (x,y) do you wish to take? (n)'
11     READ(*,*,iostat=error) n
       IF(error.NE.0) THEN
              WRITE(*,*)'You''ve entered an incorrect value. Try again'
              GOTO 11
       ENDIF

* main loop to calculate result using Euler's method
       do i = 1, n
              x = x + h
              y = y + (h * f(x, y))
       ENDDO

* print solution to the equation
       WRITE(*,*) 'The solution to this differential equation at:'
       WRITE(*,*) ' x = ', x
       WRITE(*,*) ' is: ', y

* terminate the program
       CALL sleep(1)
       WRITE(*,*) ''
       WRITE(*,*) 'Press ''A'' to try with a different amount of steps.'
       WRITE(*,*) 'Press any other key to terminate the program.'
       READ(*,*,iostat=error) exit
       IF(exit.eq.'A') THEN
              GOTO 10
       ENDIF
       END

* function to calculate f(x,y)
       REAL FUNCTION f(x,y)
       REAL :: x, y
       f = (x**3) * (EXP(-2*x)) - (2*y)
       END