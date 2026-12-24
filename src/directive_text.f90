! Directive cleaning and extension checks on raw text and macro bodies.
module directive_text
    use iso_fortran_env, only: error_unit, int8
    use bulk_scanner, only: scan_file, code_token, directive
    use source_selection, only: line_breaks
    implicit none
    private
    public :: clean, validate_macro, validate_extensions
contains
    ! Policy is separate from scanning. Negative ends mark continued string
    ! fragments, which may look like numbers but are still literal text.
    recursive subroutine validate_extensions(path,text,ends,kinds,raw,ok,origin,directives_only,physical)
        character, optional, intent(in) :: physical(:)
        logical, optional, intent(in) :: directives_only
        character(*), intent(in) :: path
        character, intent(in) :: text(:)
        integer, intent(in) :: ends(:)
        integer(int8), intent(in) :: kinds(:)
        logical, intent(in) :: raw
        logical, intent(out) :: ok
        integer, optional, intent(in) :: origin
        integer :: i,a,b,j,line,p,start,number
        logical :: numeric,joined,cleaned,only_cpp
        character(:), allocatable :: body
        ok=.true.
        only_cpp=.false.
        if (present(directives_only)) only_cpp=directives_only
        line=1
        if (present(origin)) line=origin
        b=0
        numeric=.false.
        joined=.false.
        do i=1,size(ends)
            a=b+1
            b=abs(ends(i))
            if (b<a) cycle
            if (text(a)==achar(10).or.text(a)==achar(13)) then
                line=line+1
                if (.not.joined) numeric=.false.
                cycle
            end if
            if (only_cpp) then
                if (kinds(i)/=directive.or.text(a)/='#') cycle
            else
                if (ends(i)<0.or.kinds(i)/=code_token) cycle
            end if
            select case(text(a))
            case ('#')
                ! Configured preprocessing checks active definitions itself.
                if (.not.raw) cycle
                body=transfer(text(a+1:b),repeat(' ',b-a))
                j=i
                do while(len(body)>0.and.j+2<=size(ends))
                    if (body(len(body):)/=achar(92)) exit
                    if (kinds(j+2)/=directive) exit
                    j=j+2
                    body=body(:len(body)-1)//transfer(text(ends(j-1)+1:ends(j)),repeat(' ',ends(j)-ends(j-1)))
                end do
                if (scan(body,'qQ')==0) cycle
                call clean(body,cleaned)
                if (.not.cleaned) cycle
                body=adjustl(body)
                if (index(body,'define ')/=1) cycle
                call validate_macro(path,line,body(8:),ok)
                if (.not.ok) return
                cycle
            case ('&')
                joined=numeric
                cycle
            case (' ',achar(9),'!')
                if (.not.joined) numeric=.false.
                cycle
            case ('0':'9','.')
                if (text(a)=='.') then
                    numeric=.false.
                    if (a==b) cycle
                    if (text(a+1)<'0'.or.text(a+1)>'9') cycle
                end if
                numeric=.true.
                start=a
                number=line
            case ('q','Q')
                if (.not.joined.or..not.numeric) cycle
                if (b>a) then
                    if (index('0123456789',text(a+1))==0) cycle
                end if
            case default
                numeric=.false.
                joined=.false.
                cycle
            end select
            joined=.false.
            do p=a,b
                select case(text(p))
                case ('_','e','E','d','D')
                    numeric=.false.
                    exit
                case ('q','Q')
                    if (present(physical)) number=1+line_breaks(physical(:start-1))
                    write(error_unit,'(a,i0,a,*(a))') path//':',number, &
                        ': Q exponent is a nonstandard Fortran extension: ',text(start:b)
                    ok=.false.
                    return
                end select
            end do
        end do
    end subroutine

    recursive subroutine validate_macro(path,line,body,ok)
        character(*), intent(in) :: path,body
        integer, intent(in) :: line
        logical, intent(out) :: ok
        character, allocatable :: bytes(:)
        integer, allocatable :: ends(:)
        integer(int8), allocatable :: kinds(:)
        integer :: n
        ok=.true.
        if (scan(body,'qQ')==0) return
        bytes=transfer(body,[' '])
        allocate(ends(2*len(body)+1),kinds(2*len(body)+1))
        n=scan_file(bytes,ends,.true.,kinds=kinds)
        if (n>0) call validate_extensions(path,bytes,ends(:n),kinds(:n),.false.,ok,line)
    end subroutine

    subroutine clean(line, ok)
        character(*), intent(inout) :: line
        logical, intent(out) :: ok
        integer :: i, j
        character :: quote
        ok = .true.
        quote = ' '
        i = 1
        do while (i <= len(line))
            if (quote /= ' ') then
                if (line(i:i) == achar(92)) then
                    i=i+1
                else if (line(i:i) == quote) then
                    quote = ' '
                end if
            else if (line(i:i) == '"' .or. line(i:i) == "'") then
                quote = line(i:i)
            else if (line(i:i) == achar(9) .or. line(i:i) == achar(13)) then
                line(i:i) = ' '
            else if (i < len(line)) then
                if (line(i:i+1) == '//') then
                    line(i:) = ' '
                    exit
                else if (line(i:i+1) == '/*') then
                    j = index(line(i+2:),'*/')
                    if (j == 0) then
                        ok = .false.
                        return
                    end if
                    line(i:i+j+2) = ' '
                    i = i+j+2
                end if
            end if
            i = i+1
        end do
    end subroutine
end module directive_text
