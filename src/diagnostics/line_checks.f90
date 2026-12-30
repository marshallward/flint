module line_checks
    use iso_fortran_env, only: int8
    use bulk_scanner, only: blank, comment, newline, space_gap, signature, inactive_bit, matches_key
    use frontend, only: token_view
    use formatting, only: policy, rules, trailing, statement_length, line_length, mixed_indent, statement_tabs
    use format_rules, only: blank_lines, final_newline, split_calls, split_statements, align_comments
    use format_rules, only: procedure_blanks, block_blanks, declaration_blank
    use format_rules, only: explicit_end
    use format_rules, only: split_declarations, split_arguments
    use source_edits, only: edit, edit_batch
    implicit none
    private
    public :: check_lines, protected_lines
    integer, parameter :: code_limit = 132, line_limit = 512
    character, parameter :: tab = achar(9)
    character(*), parameter :: red = achar(27)//'[31m', background = achar(27)//'[41m', reset = achar(27)//'[0m'
contains
    ! Resolve project selections on this snapshot. Protect entire physical
    ! lines, including comments and whitespace between the header and END.
    subroutine protected_lines(opts,path,v,ends,kinds,mask,failure)
        type(policy), intent(in) :: opts
        character(*), optional, intent(in) :: path
        type(token_view), intent(in) :: v
        integer, intent(in) :: ends(:)
        integer(int8), intent(in) :: kinds(:)
        logical, allocatable, intent(out) :: mask(:)
        character(:), allocatable, intent(out) :: failure
        integer :: i,j,t,a,b,left,right
        integer, allocatable :: breaks(:)
        logical :: found
        allocate(mask(1+count(ibclr(kinds,trailz(inactive_bit))==newline)),source=.false.)
        if (.not.allocated(opts%protect)) return
        if (.not.present(path).or..not.associated(v%units)) then
            failure='format.protect requires a canonical path and physical program units'
            return
        end if
        if (len(path)==0) then
            failure='cannot resolve source path for format.protect'
            return
        end if
        do i=1,size(opts%protect)
            associate(entry=>opts%protect(i))
                if (entry%path/=path) cycle
                if (.not.allocated(breaks)) breaks=pack(ends,ibclr(kinds,trailz(inactive_bit))==newline)
                found=.false.
                do j=1,size(v%units)
                    associate(unit=>v%units(j))
                        t=unit%name
                        if (t<=0.or.t>size(v%lo)) cycle
                        if (.not.matches_key(v%text,v%lo(t),v%hi(t),entry%name)) cycle
                        if (unit%closing==0) then
                            failure='incomplete protected unit: '//entry%name
                            return
                        end if
                        a=v%source_lo(v%stmt(unit%first)+1)
                        b=v%source_hi(v%stmt(unit%closing+1))
                        left=1+count(breaks<=a)
                        right=1+count(breaks<b)
                        mask(left:right)=.true.
                        found=.true.
                    end associate
                end do
                if (.not.found) then
                    failure='missing protected unit: '//entry%name
                    return
                end if
            end associate
        end do
    end subroutine

    subroutine check_lines(opts,path,text,ends,kinds,color,issues,changes,n,mask,validate_only)
        type(policy), intent(in) :: opts
        character(*), intent(in) :: path
        character, intent(in) :: text(:)
        integer, intent(in) :: ends(:)
        integer(int8), intent(in) :: kinds(:)
        logical, intent(in) :: color
        logical, intent(inout) :: issues
        type(edit), allocatable, intent(inout) :: changes(:)
        integer, intent(inout) :: n
        logical, intent(in) :: mask(:)
        logical, optional, intent(in) :: validate_only
        integer :: i, first, prev, number, code_end, indent, next, kept
        logical :: mixed, tabs, validate, silent, propose, splice
        integer :: output_unit, blanks, ending_start
        type(edit_batch) :: cleanup,combined

        output_unit=opts%diagnostic_unit()
        silent=.false.
        if (present(validate_only)) silent=validate_only
        propose=silent.or.opts%diff.or.opts%write_file
        validate=n>0.and.propose
        if (.not.any(opts%enabled(trailing:)).and.n==0) return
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
        n=kept
        if (cleanup%count>0) then
            call move_alloc(changes,combined%items)
            combined%count=n
            call combined%combine(cleanup)
            call move_alloc(combined%items,changes)
            n=combined%count
        end if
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
            if (mask(number)) then
                blanks=0
                splice=.false.
                do while(next<=n)
                    if (changes(next)%first>=finish.and.last/=finish) exit
                    next=next+1
                end do
                return
            end if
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
            remove=excess.and.propose.and.opts%fix(blank_lines).and..not.splice
            splice=unsafe_end
            trim_line=opts%enabled(trailing).and.trimmed<last.and.propose.and.opts%fix(trailing).and..not.unsafe_end
            missing=opts%enabled(final_newline).and.last==finish
            if (remove) then
                call cleanup%append(first-1,finish,'',blank_lines)
            else
                if (trim_line) call cleanup%append(trimmed,last,'',trailing)
                if (missing.and.propose.and.opts%fix(final_newline).and..not.unsafe_end) then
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
            if (validate) then
                call validate_spacing(last,code)
            else
                do while(next<=n)
                    if (changes(next)%first>=finish.and.last/=finish) exit
                    kept=kept+1
                    if (kept/=next) changes(kept)=changes(next)
                    next=next+1
                end do
            end if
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

        ! Count code and comment columns separately. A planned line break
        ! starts a fresh column count at the replacement's indentation.
        subroutine validate_spacing(last,code)
            integer, intent(in) :: last,code
            integer :: start,delta,j,comment_delta,origin,width,growth
            logical :: too_wide
            too_wide=.false.
            origin=first
            comment_delta=0
            start=next
            delta=0
            do while(next<=n)
                associate(e=>changes(next))
                    if (e%first>=last.and.e%tag/=explicit_end) exit
                    if (e%first>last) exit
                    if (opts%fix(e%tag)) then
                        growth=len(e%replacement)-(e%last-e%first)
                        select case(e%tag)
                        case(procedure_blanks,block_blanks,declaration_blank)
                            ! A standalone empty line adds no code columns.
                        case(align_comments)
                            comment_delta=comment_delta+growth
                        case(split_calls,split_statements,split_declarations:split_arguments)
                            width=e%first-origin+1+delta
                            width=width-count(iand(iachar(text(origin:e%first)),192)==128)
                            if (e%tag/=split_statements) width=width+2
                            if (width>code_limit) too_wide=.true.
                            origin=e%last+1
                            delta=len(e%replacement)-len_trim(e%replacement)
                        case default
                            delta=delta+growth
                        end select
                    end if
                end associate
                next=next+1
            end do
            if (origin/=first) delta=delta-(origin-first)+count(iand(iachar(text(first:origin-1)),192)==128)
            if (too_wide.or.(delta>0.and.overflow(code,code_limit-delta)<=code)) then
                call blocked(statement_length,'code would exceed 132 characters')
                return
            end if
            delta=delta+comment_delta
            if (opts%enabled(line_length).and.delta>0.and.overflow(last,line_limit-delta)<=last) then
                call blocked(line_length,'line would exceed 512 characters')
                return
            end if
            do j=start,next-1
                if (.not.opts%fix(changes(j)%tag)) then
                    issues=.true.
                    if (.not.silent) then
                        call message(changes(j)%tag,'Fix disabled')
                        write(output_unit,'(*(a))') text(first:last)
                    end if
                    cycle
                end if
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
