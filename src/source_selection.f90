! A temporary scanner view. No insertion or deletion: every selected byte
! still has its physical offset. Most files need no additional buffer.
module source_selection
    use iso_fortran_env, only: int8, error_unit
    use bulk_scanner, only: bom, blank, space_gap, comment, directive, newline, inactive_bit
    implicit none
    private
    public :: select_source, restore_gaps, line_breaks
contains
    pure integer function line_breaks(text) result(n)
        character, intent(in) :: text(:)
        integer :: i
        n=count(text==achar(10))
        do i=1,size(text)
            if (text(i)/=achar(13)) cycle
            if (i<size(text)) then
                if (text(i+1)==achar(10)) cycle
            end if
            n=n+1
        end do
    end function

    subroutine select_source(path,text,cpp,openmp,fixed,selected,ok)
        character(*), intent(in) :: path
        character, intent(in) :: text(:)
        logical, intent(in) :: cpp,openmp,fixed
        character, allocatable, intent(out) :: selected(:)
        logical, intent(out) :: ok
        integer :: i,n,first,start,last
        character :: quote
        logical :: leading,control,skip,conditional

        ok=.true.
        n=size(text)
        if (n<2) return
        if (.not.cpp.and..not.openmp) return
        if (.not.openmp.or..not.any(text=='$')) then
            if (.not.cpp.or..not.any(text(:n-1)=='/'.and.text(2:)=='*')) return
        end if
        i=1
        if (n>=3) then
            if (transfer(text(:3),bom)==bom) i=4
        end if
        quote=' '
        do while (i<=n)
            first=i
            last=first
            leading=.true.
            conditional=.false.
            control=.false.
            skip=.false.
            do while (i<=n)
                if (text(i)==achar(10).or.text(i)==achar(13)) exit
                if (skip) then
                    i=i+1
                    cycle
                end if
                if (leading) then
                    if (openmp.and..not.conditional.and.sentinel()) then
                        call hide(i,i+1)
                        i=i+2
                        conditional=.true.
                        cycle
                    end if
                    if (index(blank,text(i))/=0) then
                        i=i+1
                        cycle
                    end if
                    if ((fixed.and.i==first.and.index('Cc*',text(i))/=0).or. &
                        (text(i)=='!'.and..not.(fixed.and.i==first+5))) then
                        skip=.true.
                        cycle
                    end if
                    control=text(i)=='#'.and..not.(fixed.and.i==first+5)
                end if
                if (quote/=' '.and..not.control) then
                    if (text(i)==quote) quote=' '
                else if (text(i)=='"'.or.text(i)=="'") then
                    if (control) then
                        ! Directive quotes are local to the directive.
                        start=i
                        do while (i<n)
                            if (text(i+1)==achar(10).or.text(i+1)==achar(13)) exit
                            i=i+1
                            if (text(i)==achar(92).and.i<n) then
                                if (text(i+1)/=achar(10).and.text(i+1)/=achar(13)) i=i+1
                                cycle
                            end if
                            if (text(i)==text(start)) exit
                        end do
                    else
                        quote=text(i)
                    end if
                else if (text(i)=='!'.and..not.control.and..not.(fixed.and.i==first+5)) then
                    skip=.true.
                else if (cpp.and.text(i)=='/'.and.i<n) then
                    if (text(i+1)=='*') then
                        start=i
                        i=i+2
                        do while (i<n)
                            if (text(i)=='*'.and.text(i+1)=='/') exit
                            i=i+1
                        end do
                        if (i>=n) then
                            write(error_unit,'(a,i0,a)') path//':',1+line_breaks(text(:start)), &
                                ': unterminated CPP block comment'
                            ok=.false.
                            return
                        end if
                        call hide(start,i+1)
                        i=i+2
                        cycle
                    else if (control.and.text(i+1)=='/') then
                        skip=.true.
                    end if
                end if
                leading=.false.
                if (index(blank,text(i))==0) last=i
                i=i+1
            end do
            if (.not.fixed.and..not.leading.and..not.control) then
                if (text(last)/='&') quote=' '
            end if
            i=i+1
        end do
    contains
        logical function sentinel()
            sentinel=.false.
            if (i>=n) return
            if (text(i+1)/='$') return
            if (fixed) then
                if (i/=first.or.index('Cc*!',text(i))==0) return
                if (i+2<=n) then
                    if (index('0123456789 '//achar(9),text(i+2))==0) return
                end if
            else
                if (text(i)/='!') return
                if (i+2<=n) then
                    if (index(blank//'&'//achar(10)//achar(13),text(i+2))==0) return
                end if
            end if
            sentinel=.true.
        end function

        subroutine hide(a,b)
            integer, intent(in) :: a,b
            if (.not.allocated(selected)) selected=text
            selected(a:b)=' '
        end subroutine
    end subroutine

    ! Restore physical comments, sentinels and line endings after logical
    ! statement assembly. Embedded newlines must not end the statement.
    subroutine restore_gaps(text,selected,ends,kinds,n)
        character, intent(in) :: text(:),selected(:)
        integer, intent(inout) :: ends(:),n
        integer(int8), intent(inout) :: kinds(:)
        integer :: i,a,b,p,j,k
        integer(int8) :: kind,flag
        ! Move the original records to the tail and split them in order.
        k=size(ends)-n
        ends(k+1:)=ends(:n)
        kinds(k+1:)=kinds(:n)
        n=0
        b=0
        do i=k+1,size(ends)
            a=b+1
            b=ends(i)
            kind=kinds(i)
            flag=iand(kind,inactive_bit)
            if (kind-flag==directive) then
                ! A directive owns its whole line, including CPP comments.
                p=a
                do while (p<=b)
                    if (text(p)==achar(10).or.text(p)==achar(13)) then
                        if (p>a) call push(p-1,kind)
                        if (p<b.and.text(p)==achar(13)) then
                            if (text(p+1)==achar(10)) p=p+1
                        end if
                        call push(p,newline+flag)
                        a=p+1
                    end if
                    p=p+1
                end do
                if (a<=b) call push(b,kind)
                cycle
            else if (kind-flag/=space_gap) then
                call push(b,kind)
                cycle
            end if
            p=a
            do while (p<=b)
                if (text(p)==selected(p)) then
                    p=p+1
                    cycle
                end if
                if (p>a) call push(p-1,kind)
                if (text(p)=='/') then
                    j=p+2
                    do while (j<b)
                        if (text(j)=='*'.and.text(j+1)=='/') exit
                        if (text(j)==achar(10).or.text(j)==achar(13)) then
                            if (j>p) call push(j-1,comment+flag)
                            if (text(j)==achar(13).and.text(j+1)==achar(10)) j=j+1
                            call push(j,newline+flag)
                            p=j+1
                        end if
                        j=j+1
                    end do
                    call push(min(j+1,b),comment+flag)
                    p=j+2
                else
                    call push(min(p+1,b),directive+flag)
                    p=p+2
                end if
                a=p
            end do
            if (a<=b) call push(b,kind)
        end do
    contains
        subroutine push(last,category)
            integer, intent(in) :: last
            integer(int8), intent(in) :: category
            n=n+1
            ends(n)=last
            kinds(n)=category
        end subroutine
    end subroutine
end module
