module line_checks
    use iso_fortran_env, only: int8, output_unit
    use bulk_scanner, only: blank, comment, newline, space_gap, signature, inactive_bit
    use formatting, only: policy, rules, trailing, statement_length, line_length, mixed_indent, statement_tabs
    implicit none
    private
    public :: check_lines
    integer, parameter :: code_limit = 132, line_limit = 512
    character, parameter :: tab = achar(9)
    character(*), parameter :: red = achar(27)//'[31m', background = achar(27)//'[41m', reset = achar(27)//'[0m'
contains
    subroutine check_lines(opts,path,text,ends,kinds,color,issues)
        type(policy), intent(in) :: opts
        character(*), intent(in) :: path
        character, intent(in) :: text(:)
        integer, intent(in) :: ends(:)
        integer(int8), intent(in) :: kinds(:)
        logical, intent(in) :: color
        logical, intent(inout) :: issues
        integer :: i, first, prev, number, code_end, indent
        logical :: mixed, tabs

        if (.not.any(opts%enabled(trailing:))) return
        number = 1
        first = 1
        prev = 0
        call reset_line()
        ! Check the physical snapshot, including inactive code.
        do i = 1,size(ends)
            select case (ibclr(kinds(i),trailz(inactive_bit)))
            case (signature)
                first = ends(i)+1
                call reset_line()
            case (newline)
                call check_line(prev)
                number = number+1
                first = ends(i)+1
                call reset_line()
            case (comment)
                code_end = prev
            case (space_gap)
                if (prev+1 == first) then
                    indent = ends(i)
                    mixed = any(text(first:indent) == tab) .and. any(text(first:indent) == ' ')
                else if (any(text(prev+1:ends(i)) == tab)) then
                    tabs = .true.
                end if
            end select
            prev = ends(i)
        end do
        if (first <= prev) call check_line(prev)
    contains
        subroutine reset_line()
            mixed = .false.
            tabs = .false.
            indent = first-1
            code_end = size(text)
        end subroutine

        subroutine check_line(last)
            integer, intent(in) :: last
            integer :: trimmed, cut
            trimmed = strip_end(last)
            if (opts%enabled(trailing).and.trimmed < last) then
                call message(trailing,'Trailing whitespace')
                if (color) then
                    print '(*(a))', text(first:trimmed),background,text(trimmed+1:last),reset
                else
                    print '(*(a))', text(first:last),'↵'
                end if
            end if
            if (opts%enabled(statement_length)) then
                cut = overflow(strip_end(min(code_end,trimmed)),code_limit)
                if (cut <= last) call too_long(statement_length,'Code exceeds 132 characters',cut,last)
            end if
            if (opts%enabled(line_length)) then
                cut = overflow(last,line_limit)
                if (cut <= last) call too_long(line_length,'Line exceeds 512 characters',cut,last)
            end if
            if (opts%enabled(mixed_indent).and.mixed) then
                call message(mixed_indent,'Mixed tabs and spaces in indentation')
                call show_tabs(first,indent)
                print '(*(a))', text(indent+1:last)
            end if
            if (opts%enabled(statement_tabs).and.tabs) then
                call message(statement_tabs,'Tab between tokens')
                write(output_unit,'(*(a))',advance='no') text(first:indent)
                call show_tabs(indent+1,last)
                print '(a)', ''
            end if
        end subroutine

        integer function strip_end(last) result(pos)
            integer, intent(in) :: last
            pos = last
            do while (pos >= first)
                if (index(blank,text(pos)) == 0) exit
                pos = pos-1
            end do
        end function

        ! Return the byte of the first excess Unicode code point, if any.
        integer function overflow(last,limit) result(pos)
            integer, intent(in) :: last,limit
            integer :: j, chars
            pos = size(text)+1
            if (last-first+1 <= limit) return
            chars = 0
            do j = first,last
                if (iand(iachar(text(j)),192) == 128) cycle
                chars = chars+1
                if (chars > limit) then
                    pos = j
                    return
                end if
            end do
        end function

        subroutine message(rule,description)
            integer, intent(in) :: rule
            character(*), intent(in) :: description
            issues=.true.
            print '(a,i0,a)',path//':',number,': '//trim(rules(rule))//': '//description
            write(output_unit,'(a)',advance='no') '  '
        end subroutine

        subroutine too_long(rule,description,cut,last)
            character(*), intent(in) :: description
            integer, intent(in) :: rule,cut,last
            call message(rule,description)
            if (color) then
                print '(*(a))',text(first:cut-1),red,text(cut:last),reset
            else
                print '(*(a))',text(first:cut-1),'|',text(cut:last),'|'
            end if
        end subroutine

        subroutine show_tabs(left,right)
            integer, intent(in) :: left,right
            integer :: j
            do j = left,right
                if (text(j) /= tab) then
                    write(output_unit,'(a)',advance='no') text(j)
                else if (color) then
                    write(output_unit,'(a)',advance='no') red//achar(92)//'t'//reset
                else
                    write(output_unit,'(a)',advance='no') achar(92)//'t'
                end if
            end do
        end subroutine
    end subroutine
end module
