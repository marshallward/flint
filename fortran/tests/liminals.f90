program test_liminals
    use iso_fortran_env, only: int8
    use bulk_scanner, only: index_source, liminal_range, bom, signature, space_gap, comment, &
        newline, continuation_mark, separator, directive, inactive_bit, code_token
    implicit none
    character(*), parameter :: crlf = achar(13)//achar(10)
    character(*), parameter :: source = bom//'! header'//crlf//'#if 0'//crlf//'x'//crlf// &
        '#endif'//crlf//'  a;&'//crlf//'  b ! end'
    integer, parameter :: n = len(source)
    character :: text(n), mask(n)
    integer :: lo(n), hi(n), stmt(n+1), hash(n), event(n), candidate(n), counts(4), ends(2*n+1)
    integer(int8) :: kinds(2*n+1)

    text = transfer(source,text)
    mask = achar(0)
    mask(index(source,'x')) = achar(1)
    call index_source(text,lo,hi,stmt,hash,event,candidate,ends,kinds,counts,mask)
    if (counts(1) /= 2) error stop 'Expected two active tokens'
    call check_gap(0,[signature,comment,newline,directive,newline,inactive_bit+code_token, &
                      inactive_bit+newline,directive,newline,space_gap])
    call check_gap(1,[separator,continuation_mark,newline,space_gap])
    call check_gap(2,[space_gap,comment])
    if (transfer(text,source) /= source) error stop 'Changed source bytes'
contains
    subroutine check_gap(i, expected)
        integer, intent(in) :: i
        integer(int8), intent(in) :: expected(:)
        integer :: first, last, left, right
        call liminal_range(ends(:counts(4)),hi(:counts(1)),i,first,last)
        if (last-first+1 /= size(expected)) error stop 'Wrong gap length'
        if (any(kinds(first:last) /= expected)) error stop 'Wrong liminal kind'
        left = 0
        right = n
        if (i > 0) left = hi(i)
        if (i < counts(1)) right = lo(i+1)
        if (first > 1) then
            if (ends(first-1) /= left) error stop 'Gap does not start at prior token end'
        end if
        if (ends(last) /= right) error stop 'Gap does not end at next token start'
    end subroutine
end program
