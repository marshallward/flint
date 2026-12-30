module line_checks
    use iso_fortran_env, only: int8
    use bulk_scanner, only: blank, comment, newline, space_gap, signature, inactive_bit
    use formatting, only: policy, rules, trailing, statement_length, line_length, mixed_indent, statement_tabs
    use format_rules, only: blank_lines, final_newline
    use source_edits, only: edit, edit_batch
    implicit none
    private
    public :: check_lines
    integer, parameter :: code_limit = 132, line_limit = 512
    character, parameter :: tab = achar(9)
    character(*), parameter :: red = achar(27)//'[31m', background = achar(27)//'[41m', reset = achar(27)//'[0m'
contains
    subroutine check_lines(opts,path,text,ends,kinds,color,issues,changes,n,validate_only)
        type(policy), intent(in) :: opts
        character(*), intent(in) :: path
        character, intent(in) :: text(:)
        integer, intent(in) :: ends(:)
        integer(int8), intent(in) :: kinds(:)
        logical, intent(in) :: color
        logical, intent(inout) :: issues
        type(edit), allocatable, intent(inout) :: changes(:)
        integer, intent(inout) :: n
        logical, optional, intent(in) :: validate_only
        integer :: i, first, prev, number, code_end, indent, next, kept
        logical :: mixed, tabs, validate, silent, propose, splice
        integer :: output_unit, blanks, ending_start
        type(edit_batch) :: cleanup

        output_unit=opts%diagnostic_unit()
        silent=.false.
        if (present(validate_only)) silent=validate_only
        propose=silent.or.opts%diff.or.opts%write_file
        validate=n>0.and.propose
        if (.not.any(opts%enabled(trailing:)).and..not.validate) return
        next=1
        kept=0
        number = 1
        first = 1
        prev = 0
        blanks=0
        splice=.false.
        ending_start=0
        call reset_line()
        ! Check the physical snapshot, including inactive code.
        do i = 1,size(ends)
            select case (ibclr(kinds(i),trailz(inactive_bit)))
            case (signature)
                first = ends(i)+1
                call reset_line()
            case (newline)
                ending_start=prev+1
                call check_line(prev,ends(i))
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
        if (first <= prev) call check_line(prev,prev)
        if (validate) n=kept
        if (cleanup%count>0) call merge_edits()
    contains
        subroutine reset_line()
            mixed = .false.
            tabs = .false.
            indent = first-1
            code_end = size(text)
        end subroutine

        subroutine check_line(last,finish)
            integer, intent(in) :: last,finish
            integer :: trimmed, cut, code
            logical :: excess,remove,trim_line,unsafe_end,missing
            trimmed = strip_end(last)
            code = strip_end(min(code_end,trimmed))
            ! A terminal backslash can splice the next physical line in
            ! CPP. Never expose one, or remove the line it consumes.
            unsafe_end=.false.
            if (trimmed>=first) unsafe_end=text(trimmed)==achar(92)
            if (trimmed<first) then
                blanks=blanks+1
            else
                blanks=0
            end if
            excess=opts%enabled(blank_lines).and.blanks>opts%max_blank_lines
            remove=excess.and.propose.and.opts%fix_blanks.and..not.splice
            splice=unsafe_end
            trim_line=opts%enabled(trailing).and.trimmed<last.and.propose.and.opts%fix_trailing.and..not.unsafe_end
            missing=opts%enabled(final_newline).and.last==finish
            if (remove) then
                call cleanup%append(first-1,finish,'',blank_lines)
            else
                if (trim_line) call cleanup%append(trimmed,last,'',trailing)
                if (missing.and.propose.and.opts%fix_newline.and..not.unsafe_end) then
                    if (.not.trim_line.or.trimmed>=first) then
                        if (ending_start==0) then
                            call cleanup%append(last,last,achar(10),final_newline)
                        else
                            call cleanup%append(last,last,transfer(text(ending_start:first-1), &
                                repeat(' ',first-ending_start)),final_newline)
                        end if
                    end if
                    missing=.false.
                end if
            end if
            if (validate) call validate_spacing(last,code)
            if (silent.or.remove) return
            if (excess) then
                call message(blank_lines,'Too many consecutive blank lines')
                write(output_unit,'(a)') '↵'
            end if
            if (missing) then
                call message(final_newline,'Missing final newline')
                write(output_unit,'(*(a))') text(first:last)
            end if
            if (opts%enabled(trailing).and.trimmed < last.and..not.trim_line) then
                call message(trailing,'Trailing whitespace')
                if (color) then
                    write(output_unit,'(*(a))') text(first:trimmed),background,text(trimmed+1:last),reset
                else
                    write(output_unit,'(*(a))') text(first:last),'↵'
                end if
            end if
            if (opts%enabled(statement_length)) then
                cut = overflow(code,code_limit)
                if (cut <= last) call too_long(statement_length,'Code exceeds 132 characters',cut,last)
            end if
            if (opts%enabled(line_length)) then
                cut = overflow(last,line_limit)
                if (cut <= last) call too_long(line_length,'Line exceeds 512 characters',cut,last)
            end if
            if (opts%enabled(mixed_indent).and.mixed) then
                call message(mixed_indent,'Mixed tabs and spaces in indentation')
                call show_tabs(first,indent)
                write(output_unit,'(*(a))') text(indent+1:last)
            end if
            if (opts%enabled(statement_tabs).and.tabs) then
                call message(statement_tabs,'Tab between tokens')
                write(output_unit,'(*(a))',advance='no') text(first:indent)
                call show_tabs(indent+1,last)
                write(output_unit,'(a)') ''
            end if
        end subroutine

        ! Both producers use the same immutable snapshot. Keep line-length
        ! validation of intra-statement spacing independent of line deletions.
        subroutine merge_edits()
            type(edit), allocatable :: merged(:)
            integer :: a,b,k
            logical :: spacing
            allocate(merged(n+cleanup%count))
            a=1
            b=1
            do k=1,size(merged)
                spacing=b>cleanup%count
                if (a<=n.and.b<=cleanup%count) spacing=changes(a)%first<cleanup%items(b)%first
                if (spacing) then
                    merged(k)=changes(a)
                    a=a+1
                else
                    merged(k)=cleanup%items(b)
                    b=b+1
                end if
            end do
            n=size(merged)
            call move_alloc(merged,changes)
        end subroutine

        ! A spacing edit only changes ASCII gaps between tokens, never the
        ! comment suffix or newline. Its byte delta is also its column delta.
        ! Validate the combined change before exposing it to diff or write.
        subroutine validate_spacing(last,code)
            integer, intent(in) :: last,code
            integer :: start,delta,j
            start=next
            delta=0
            do while(next<=n)
                associate(e=>changes(next))
                    if (e%first>=last) exit
                    delta=delta+len(e%replacement)-(e%last-e%first)
                end associate
                next=next+1
            end do
            if (delta>0) then
                if (overflow(code,code_limit-delta)<=code) then
                    call blocked(statement_length,'code would exceed 132 characters')
                    return
                end if
                if (opts%enabled(line_length).and.overflow(last,line_limit-delta)<=last) then
                    call blocked(line_length,'line would exceed 512 characters')
                    return
                end if
            end if
            do j=start,next-1
                kept=kept+1
                if (kept/=j) changes(kept)=changes(j)
            end do
        end subroutine

        subroutine blocked(rule,reason)
            integer, intent(in) :: rule
            character(*), intent(in) :: reason
            issues=.true.
            if (silent) return
            write(output_unit,'(a,i0,a)') path//':',number,': '//trim(rules(rule))//': skipping spacing edits: '//reason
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
            write(output_unit,'(a,i0,a)') path//':',number,': '//trim(rules(rule))//': '//description
            write(output_unit,'(a)',advance='no') '  '
        end subroutine

        subroutine too_long(rule,description,cut,last)
            character(*), intent(in) :: description
            integer, intent(in) :: rule,cut,last
            call message(rule,description)
            if (color) then
                write(output_unit,'(*(a))') text(first:cut-1),red,text(cut:last),reset
            else
                write(output_unit,'(*(a))') text(first:cut-1),'|',text(cut:last),'|'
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
