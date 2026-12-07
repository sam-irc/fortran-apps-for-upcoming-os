program texteditor
use, intrinsic :: iso_fortran_env, only: output_unit
implicit none
 character(len=256) :: rawname
 character(len=:), allocatable :: usrin
 type :: line_t
 character(len=:), allocatable :: text
 end type line_t
 type(line_t), allocatable :: buf(:)
 type(line_t), allocatable :: tmp(:)
 integer :: nlines, r, c, inu, ios, i, outu, plen, oldsz
 character :: ch, s1, s2
 character(len=1024) :: lbuf
 character(len=:), allocatable :: rem
 character(len=32) :: pcmd
 logical :: fex
 character, parameter :: esc = achar(27)
 print *, "enter file name"
 read(*, '(A)') rawname
 usrin = trim(adjustl(rawname))
 if (len(usrin) .eq. 0) then
 usrin = "output.txt"
 end if
 allocate(buf(100))
 nlines = 0
!check if file already exists
 inquire(file=usrin, exist=fex)
 if (fex) then
 open(newunit=inu, file=usrin, status="old", action="read", iostat=ios)
10 read(inu, '(A)', iostat=ios) lbuf
 if (ios .eq. 0) then
 nlines = nlines + 1
 if (nlines > size(buf)) then
 oldsz = size(buf)
 allocate(tmp(oldsz * 2))
 do i = 1, oldsz
 if (allocated(buf(i)%text)) tmp(i)%text = buf(i)%text
 end do
 call move_alloc(tmp, buf)
 end if
 buf(nlines)%text = trim(lbuf)
 goto 10
 end if
 close(inu)
 end if
 if (nlines .eq. 0) then
 nlines = 1
 buf(1)%text = ""
 end if
 r = 1
 c = 1

 call execute_command_line("stty raw -echo")
 open(newunit=inu, file="/dev/stdin", access="stream", form="unformatted", action="read", iostat=ios)
!main editor loop
20 write(output_unit, '(A)', advance='no') esc // "[2J" // esc // "[H"
 do i = 1, nlines
 write(output_unit, '(A)', advance='no') buf(i)%text // char(13) // char(10)
 end do
 write(pcmd, '(A,I0,A)') esc // "[", nlines + 2, ";1H"
 write(output_unit, '(A)', advance='no') trim(pcmd) // "[ctrl+q: save and quit]"
 write(pcmd, '(A,I0,A,I0,A)') esc // "[", r, ";", c, "H"
 write(output_unit, '(A)', advance='no') trim(pcmd)
 flush(output_unit)
 read(inu, iostat=ios) ch
 if (ios /= 0) goto 99
!ctrl+q to quit
 if (iachar(ch) .eq. 17) then
 goto 99
!enter key
 else if (iachar(ch) .eq. 13 .or. iachar(ch) .eq. 10) then
 if (nlines + 1 > size(buf)) then
 oldsz = size(buf)
 allocate(tmp(oldsz * 2))
 do i = 1, oldsz
 if (allocated(buf(i)%text)) tmp(i)%text = buf(i)%text
 end do
 call move_alloc(tmp, buf)
 end if
 rem = buf(r)%text(c:)
 buf(r)%text = buf(r)%text(1:c-1)
 do i = nlines, r + 1, -1
 buf(i + 1)%text = buf(i)%text
 end do
 nlines = nlines + 1
 r = r + 1
 buf(r)%text = rem
 c = 1
!backspace
 else if (iachar(ch) .eq. 127 .or. iachar(ch) .eq. 8) then
 if (c > 1) then
 buf(r)%text = buf(r)%text(1:c-2) // buf(r)%text(c:)
 c = c - 1
 else if (r > 1) then
 plen = len(buf(r-1)%text)
 buf(r-1)%text = buf(r-1)%text // buf(r)%text
 do i = r, nlines - 1
 buf(i)%text = buf(i + 1)%text
 end do
 nlines = nlines - 1
 r = r - 1
 c = plen + 1
 end if
!arrow keys
 else if (iachar(ch) .eq. 27) then
 read(inu, iostat=ios) s1
 if (s1 .eq. "[") then
 read(inu, iostat=ios) s2
 if (s2 .eq. "A") then
 if (r > 1) r = r - 1
 else if (s2 .eq. "B") then
 if (r < nlines) r = r + 1
 else if (s2 .eq. "C") then
 if (c <= len(buf(r)%text)) c = c + 1
 else if (s2 .eq. "D") then
 if (c > 1) c = c - 1
 end if
 c = min(c, len(buf(r)%text) + 1)
 end if
!normal typing
 else if (iachar(ch) >= 32 .and. iachar(ch) <= 126) then
 buf(r)%text = buf(r)%text(1:c-1) // ch // buf(r)%text(c:)
 c = c + 1
 end if
 goto 20
!fix terminal and save
99 close(inu)
 call execute_command_line("stty sane")
 write(output_unit, '(A)') esc // "[2J" // esc // "[H"
 open(newunit=outu, file=usrin, status="replace", action="write")
 do i = 1, nlines
 write(outu, '(A)') buf(i)%text
 end do
 close(outu)
 print *, "saved!"
!return to main like calc2
 call execute_command_line('main')
end program
