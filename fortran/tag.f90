module tagging
    use iso_fortran_env, only: output_unit
    use syntax
    use declarations, only: span
    use preprocessing, only: macro_history
    implicit none
    private
    public :: tag_source
contains
    subroutine tag_source(json,path,text,lo,hi,hash,stmt,events,history)
        logical, intent(in) :: json
        type(macro_history), intent(in) :: history
        character(*), intent(in) :: path
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),stmt(:),events(:)
        type(statement), allocatable :: items(:)
        integer :: s,i,j,line,left,right,first,last,used
        character(65536) :: buffer
        character :: marker

        call classify(text,lo,hi,hash,stmt,events,history,items)
        line = 1
        used = 0
        i = 1
        left = 1
        do s = 1,size(stmt)-1
            first = stmt(s)+1
            last = stmt(s+1)
            do while (i <= lo(first))
                if (eol(i)) then
                    call skip_crlf(i)
                    line = line+1
                    ! A preceding continued statement may already have
                    ! consumed the start of this physical line.
                    left = max(left,i+1)
                end if
                i = i+1
            end do
            if (json) then
                call record()
                cycle
            end if
            ! Keep intervening comments and disabled lines. A semicolon
            ! between two statements on one line goes with the second.
            right = size(text)
            if (s < size(stmt)-1) then
                right = lo(last+1)
                do while (right > hi(last))
                    if (eol(right)) exit
                    right = right-1
                end do
            end if
            if (eol(right)) then
                if (text(right) == achar(10) .and. right > 1) then
                    if (text(right-1) == achar(13)) right = right-1
                end if
                right = right-1
            end if
            marker = items(s)%tag
            j = left
            do while (j <= right)
                if (eol(j)) then
                    call show_line(left,j-1,marker)
                    call skip_crlf(j)
                    left = j+1
                    marker = ' '
                end if
                j = j+1
            end do
            call show_line(left,right,marker)
            left = right+1
        end do
        if (used > 0) print '(a)',buffer(:used-1)
    contains
        subroutine show_line(a,b,tag)
            integer, intent(in) :: a,b
            character, intent(in) :: tag
            character(*), parameter :: separator = '│ '
            integer, parameter :: prefix = 1+len(separator)
            integer :: length,k
            ! Batch complete lines. The record terminator supplies the final LF.
            length = prefix+(b-a+1)+1
            if (used+length > len(buffer)) then
                if (used > 0) print '(a)',buffer(:used-1)
                used = 0
                if (length > len(buffer)) then
                    print '(3a)',tag,separator,transfer(text(a:b),repeat(' ',b-a+1))
                    return
                end if
            end if
            buffer(used+1:used+prefix) = tag//separator
            used = used+prefix
            do k = a,b
                used = used+1
                buffer(used:used) = text(k)
            end do
            used = used+1
            buffer(used:used) = achar(10)
        end subroutine

        logical function eol(k)
            integer, intent(in) :: k
            eol = text(k) == achar(10) .or. text(k) == achar(13)
        end function

        subroutine skip_crlf(k)
            integer, intent(inout) :: k
            if (text(k) == achar(13) .and. k < size(text)) then
                if (text(k+1) == achar(10)) k = k+1
            end if
        end subroutine

        subroutine offsets(range)
            type(span), intent(in) :: range
            write(output_unit,'(a,i0,a,i0,a)',advance='no') '[',lo(range%first),',',hi(range%last),']'
        end subroutine

        subroutine record()
            integer :: t,k
            associate(item => items(s), d => items(s)%decl)
                write(output_unit,'(a,i0,a,i0,a,i0,a)',advance='no') &
                    '{"path":'//path//',"statement":',s,',"line":',line,',"scope":',item%scope, &
                    ',"tag":"'//item%tag//'","kind":"'//trim(item%kind)//'","span":'
                call offsets(span(first,last))
                t = item%name
                if (t > 0) then
                    if (hash(t) /= 0) write(output_unit,'(*(a))',advance='no') ',"name":"',text(lo(t)+1:hi(t)),'"'
                end if
                if (item%closing > 0) write(output_unit,'(a,i0)',advance='no') ',"closing":',item%closing
                if (allocated(d%entities)) then
                    write(output_unit,'(a)',advance='no') ',"type":'
                    call offsets(d%spec)
                    write(output_unit,'(a)',advance='no') ',"attributes":['
                    do k = 1,size(d%attributes)
                        if (k > 1) write(output_unit,'(a)',advance='no') ','
                        call offsets(d%attributes(k))
                    end do
                    write(output_unit,'(a)',advance='no') '],"entities":['
                    do k = 1,size(d%entities)
                        if (k > 1) write(output_unit,'(a)',advance='no') ','
                        t = d%entities(k)%tokens%first
                        write(output_unit,'(*(a))',advance='no') '{"name":"',text(lo(t)+1:hi(t)),'","span":'
                        call offsets(d%entities(k)%tokens)
                        if (d%entities(k)%initialization%first > 0) then
                            write(output_unit,'(a)',advance='no') ',"initialization":'
                            call offsets(d%entities(k)%initialization)
                        end if
                        write(output_unit,'(a)',advance='no') '}'
                    end do
                    write(output_unit,'(a)',advance='no') ']'
                end if
            end associate
            print '(a)', '}'
        end subroutine
    end subroutine
end module
