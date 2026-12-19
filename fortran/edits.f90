module source_edits
    use iso_c_binding
    use iso_fortran_env, only: error_unit
    implicit none
    private
    public :: edit, apply_edits

    ! Sorted, zero-based half-open ranges in the original snapshot.
    type edit
        integer :: first, last, rule
        character(:), allocatable :: replacement
    end type
    interface
        integer(c_int) function replace_source(path,original,n,edited,m) bind(c)
            import c_char,c_int,c_size_t
            character(c_char), intent(in) :: path(*),original(*),edited(*)
            integer(c_size_t), value :: n,m
        end function
    end interface
contains
    subroutine apply_edits(path,text,changes,rules,diff,write_file,ok)
        character(*), intent(in) :: path,rules(:)
        character, contiguous, intent(in) :: text(:)
        type(edit), intent(in) :: changes(:)
        logical, intent(in) :: diff,write_file
        logical, intent(out) :: ok
        character, allocatable :: output(:)
        integer :: i,j,k,left,right,n,offset,number,first,last,group
        integer, allocatable :: start(:), adjusted(:)
        logical, allocatable :: changed(:)
        logical :: seen(size(rules))

        ok = .false.
        n = size(text)
        left = 0
        do i = 1,size(changes)
            associate(e => changes(i))
                if (e%first < left .or. e%last < e%first .or. e%last > size(text)) then
                    write(error_unit,'(a)') path//': invalid or overlapping edits'
                    return
                end if
                n = n + len(e%replacement) - (e%last-e%first)
                left = e%last
            end associate
        end do
        allocate(output(n))
        left = 0
        offset = 0
        do i = 1,size(changes)
            associate(e => changes(i))
                output(left+offset+1:e%first+offset) = text(left+1:e%first)
                do j = 1,len(e%replacement)
                    output(e%first+offset+j) = e%replacement(j:j)
                end do
                left = e%last
                offset = offset+e%first+len(e%replacement)-left
            end associate
        end do
        output(left+offset+1:) = text(left+1:)
        if (diff .or. .not. write_file) then
            ! Spacing edits preserve line count. Track both sets of offsets
            ! so diagnostics and unified diffs refer to the same snapshot.
            n = count(text == achar(10))+count(text == achar(13))+2
            allocate(start(n),adjusted(n),changed(n))
            changed = .false.
            number = 0
            k = 1
            left = 1
            offset = 0
            do while (left <= size(text))
                number = number+1
                start(number) = left
                adjusted(number) = left+offset
                right = left
                do while (right <= size(text))
                    if (text(right) == achar(10) .or. text(right) == achar(13)) exit
                    right = right+1
                end do
                seen = .false.
                do while (k <= size(changes))
                    associate(e => changes(k))
                        if (e%first >= right) exit
                        changed(number) = .true.
                        if (.not. diff .and. .not. seen(e%rule)) then
                            print '(a,i0,a,*(a))',path//':',number,': '//trim(rules(e%rule))//': ',text(left:right-1)
                        end if
                        seen(e%rule) = .true.
                        offset = offset + len(e%replacement) + e%first-e%last
                    end associate
                    k = k+1
                end do
                left = right+1
                if (right < size(text)) then
                    if (text(right) == achar(13) .and. text(right+1) == achar(10)) left = left+1
                end if
            end do
            start(number+1) = size(text)+1
            adjusted(number+1) = size(output)+1
        end if
        if (diff) then
            print '(a)', '--- '//path,'+++ '//path
            i = 1
            do while (i <= number)
                if (.not. changed(i)) then
                    i = i+1
                    cycle
                end if
                first = max(1,i-3)
                last = min(number,i+3)
                do while (i <= min(number,last+4))
                    if (changed(i)) last = min(number,i+3)
                    i = i+1
                end do
                print '(a,i0,a,i0,a,i0,a,i0,a)', '@@ -',first,',',last-first+1,' +',first,',',last-first+1,' @@'
                j = first
                do while (j <= last)
                    if (.not. changed(j)) then
                        call emit(' ',text(start(j):start(j+1)-1))
                        j = j+1
                        cycle
                    end if
                    group = j
                    do while (j <= last)
                        if (.not. changed(j)) exit
                        call emit('-',text(start(j):start(j+1)-1))
                        j = j+1
                    end do
                    do k = group,j-1
                        call emit('+',output(adjusted(k):adjusted(k+1)-1))
                    end do
                end do
            end do
        end if
        ok = .true.
        if (write_file) then
            ok = replace_source(path//c_null_char,text,size(text,kind=c_size_t),output,size(output,kind=c_size_t)) == 0
            if (ok .and. .not. diff) print '(a)',path
        end if
    end subroutine

    subroutine emit(prefix,line)
        character, intent(in) :: prefix,line(:)
        integer :: n
        n = size(line)
        if (line(n) == achar(10) .or. line(n) == achar(13)) then
            print '(*(a))',prefix,line(:n-1)
        else
            print '(*(a))',prefix,line
            print '(a)',achar(92)//' No newline at end of file'
        end if
    end subroutine
end module
