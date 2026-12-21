! Formatting policy and file I/O stay outside the in-memory edit engine.
module format_output
    use iso_c_binding, only: c_int, c_char, c_size_t, c_null_char
    use iso_fortran_env, only: error_unit, output_unit
    use source_edits, only: edit, validate_edits, apply_edits, verify_edits
    use source_diff, only: write_diff
    use formatting, only: policy, rules
    implicit none
    private
    public :: finish_spacing
    interface
        integer(c_int) function replace_source(path,original,n,edited,m) bind(c)
            import c_char,c_int,c_size_t
            character(c_char), intent(in) :: path(*),original(*),edited(*)
            integer(c_size_t), value :: n,m
        end function
    end interface
contains
    subroutine finish_spacing(opts,path,text,changes,ok)
        type(policy), intent(in) :: opts
        character(*), intent(in) :: path
        character, contiguous, intent(in) :: text(:)
        type(edit), intent(in) :: changes(:)
        logical, intent(out) :: ok
        character, allocatable :: output(:)

        if (opts%diff.or.opts%write_file) then
            call apply_edits(text,changes,output,ok)
        else
            call validate_edits(text,changes,ok)
        end if
        if (.not.ok) then
            write(error_unit,'(a)') path//': invalid or overlapping edits'
            return
        end if
        if (.not.allocated(output)) then
            call report_spacing(path,text,changes)
            return
        end if
        if (opts%diff) then
            call write_diff(output_unit,path,text,changes,output,ok)
        else
            ok=verify_edits(text,changes,output)
        end if
        if (.not.ok) then
            write(error_unit,'(a)') path//': cannot verify edits or encode patch filename'
            return
        end if
        if (opts%write_file) then
            ok=replace_source(path//c_null_char,text,size(text,kind=c_size_t),output,size(output,kind=c_size_t))==0
            if (ok.and..not.opts%diff) print '(a)',path
        end if
    end subroutine

    ! Report once per rule on each original physical line. No output
    ! snapshot, line table or new line numbers are needed for diagnostics.
    subroutine report_spacing(path,text,changes)
        character(*), intent(in) :: path
        character, intent(in) :: text(:)
        type(edit), intent(in) :: changes(:)
        logical :: seen(size(rules))
        integer :: left,right,number,k,rule
        left=1
        number=0
        k=1
        do while(left<=size(text).and.k<=size(changes))
            number=number+1
            right=left
            do while(right<=size(text))
                if (text(right)==achar(10).or.text(right)==achar(13)) exit
                right=right+1
            end do
            seen=.false.
            do while(k<=size(changes))
                if (changes(k)%first>=right) exit
                rule=changes(k)%tag
                if (.not.seen(rule)) print '(a,i0,a,*(a))',path//':',number,': '//trim(rules(rule))//': ',text(left:right-1)
                seen(rule)=.true.
                k=k+1
            end do
            left=right+1
            if (right<size(text)) then
                if (text(right)==achar(13).and.text(right+1)==achar(10)) left=left+1
            end if
        end do
    end subroutine
end module
