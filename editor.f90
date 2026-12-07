PROGRAM texteditor
implicit none
intger :: io, op
character(len=32) :: file
character(len=256) :: input
print *, 'enter file name and extention'
read(*,*) file
10 print *, 'enter operation(1 for read 2 for write, 3 for append[new line] 4 to exit)'
read(*,*) op
if (op .eq. 1) then
