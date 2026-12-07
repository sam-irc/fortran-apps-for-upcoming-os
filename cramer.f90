program linsolver
implicit none
real :: x, a1, a2, b1, b2, c1, c2
real :: y
print *, "enter a1,   b1,   and c1"
!read
read(*,*) a1, b1, c1
print *, "enter a2, b2, and c2"
read(*,*) a2, b2, c2
print *, "x=", ((c1 * b2) - (c2 * b1)) / ((a1 * b2) - (a2 * b1))
print *, "y=", ((a1 * c2) - (a2 * c1)) / ((a1 * b2) - (a2 * b1))
call execute_command_line('main')
end program
