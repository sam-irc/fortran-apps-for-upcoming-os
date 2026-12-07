 program calc2
implicit none
 real :: a
 real :: form
 real :: form2
 real :: b
 real :: c
 real :: x
 real :: y
 character :: oper
 real :: res, q, w, rep
 real, parameter :: pi = 3.14159265
!so many variables
10  print *, "enter formula number, or -1 for help"
 read(*,*) form
 if (form == 1.0) then
!pothag therom
!I cant spell right now
 print *, "type in A, and B"
 read(*,*) a, b
 print *, sqrt((a ** 2) + (b ** 2))
!broken possibly
 else if (form == 2.0) then
print *, "enter y1, x1, x2, y2 in that order"
 read(*,*) a, b, x, y
q = y - b
w = x - a
res = q / w
print *, res
else if ( form == 3.0) then
print *,"enter 1 for d, 2 or v, or 3 for m"
read(*,*) form2
!no way this math is correct
if (form2 .eq. 1) then
print *, "enter m, and v"
read(*,*) a, b
print *, a / b
else if (form .eq. 2) then
print *, "enter d and m"
read(*,*) a, b
print *, a / b
else if (form .eq. 3) then
print *, "enter v and d"
read(*,*) a, b
print *, a * b
 end if
 else if (form .eq. -1) then
 print *, "enter 1 for pothag therom, enter 2 for slope fomula, enter 3 for density formula, enter 4 for delta v equaition, enter 5 to solve a standard form liniar equaition, enter 6 to solve the area of a circle, 7 to solve 2 liniar equations,"
 goto 10
 else if (form .eq. 4) then
 print *, 'enter exaust velocity'
 read(*,*) a
 print *, "enter mass when full"
 read(*,*) b
 print *, 'enter mass when empty'
 read(*,*) c
 print *, a * log( b / c)
 else if (form .eq. 5) then
 print *, 'enter m, b, min number you want displayed, and max number you want displayed'
 read(*,*) a, b, x, c
 do while (x <= c)
 print *, a * x + b, x
 x = x + 1
 end do
 else if (form .eq. 6) then
print *, 'enter radius of circle'
read(*,*) a
print *, pi * a ** 2
else if (form .eq. 7) then
call execute_command_line('./linsolver')
else if (form .eq. 8) then
call execute_command_line('./2stagedv')
 end if
 print *, "return to main? (1 or 0)"
 read(*,*) rep
 if (rep .eq. 1) then
call execute_command_line('main')
else
goto 10
end if
 end program
