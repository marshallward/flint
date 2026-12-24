! J3/24-007 R1301-R1322. FORMAT has its own boundaries: e.g. a single
! token PE12 can straddle a scale factor and the next edit descriptor.
module format_syntax
    use bulk_scanner, only: lower
    use declarations, only: span
    use semantic_views, only: semantic_source
    implicit none
    private
    public :: format_spec, format_item, read_format
    type format_item
        character(10) :: code=''
        integer :: rule=0,parent=0
        type(span) :: chars,repeat,width,digits,exponent,parameter,string,values
    end type
    type format_spec
        logical :: complete=.false.
        integer :: count=0,error=0,first_token=0
        character(:), allocatable :: text
        integer, allocatable :: starts(:)
        type(format_item), allocatable :: items(:)
    end type
contains
    subroutine read_format(v,a,b,f)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: a,b
        type(format_spec), intent(out) :: f
        integer :: i,n,p,data_count
        character(:), allocatable :: text
        logical :: ok
        if (a>b) return
        f%first_token=a
        allocate(f%starts(b-a+2))
        n=0
        do i=a,b
            f%starts(i-a+1)=n+1
            n=n+v%hi(i)-v%lo(i)
        end do
        f%starts(b-a+2)=n+1
        allocate(character(n)::f%text)
        p=0
        do i=a,b
            f%text(p+1:p+v%hi(i)-v%lo(i))=transfer(v%text(v%lo(i)+1:v%hi(i)),repeat(' ',v%hi(i)-v%lo(i)))
            p=p+v%hi(i)-v%lo(i)
        end do
        text=lower(f%text)//'   '
        allocate(f%items(8))
        data_count=0
        p=1
        ok=text(1:1)=='('
        if (ok) call group(0,0)
        f%complete=ok.and.p==n+1
        if (.not.f%complete) f%error=p
    contains
        logical function digit()
            digit=text(p:p)>='0'.and.text(p:p)<='9'
        end function

        subroutine number(field,signed,positive)
            type(span), intent(out) :: field
            logical, intent(in) :: signed,positive
            integer :: start
            start=p
            if (signed.and.index('+-',text(p:p))>0) p=p+1
            if (.not.digit()) then
                ok=.false.
                return
            end if
            do while(digit())
                p=p+1
            end do
            field=span(start,p-1)
            if (positive.and.verify(text(start:p-1),'0')==0) ok=.false.
        end subroutine

        subroutine literal(field)
            type(span), intent(out) :: field
            character :: quote
            integer :: start
            start=p
            quote=text(p:p)
            p=p+1
            do while(p<=n)
                p=p+1
                if (text(p-1:p-1)/=quote) cycle
                if (text(p:p)/=quote) then
                    field=span(start,p-1)
                    return
                end if
                p=p+1
            end do
            ok=.false.
        end subroutine

        recursive subroutine group(parent,depth)
            integer, intent(in) :: parent,depth
            type(format_item), allocatable :: more(:)
            type(format_item) :: item
            character(10) :: previous
            integer :: id,before
            logical :: comma
            if (depth>64) then
                ok=.false.
                return
            end if
            p=p+1
            previous=''
            comma=.true.
            if (parent==0.and.text(p:p)==')') then
                p=p+1
                return
            end if
            do
                item=format_item(parent=parent)
                item%chars%first=p
                call descriptor(item)
                if (.not.ok) return
                if (.not.comma.and.previous/='/'.and.previous/=':'.and.item%code/=':') then
                    if (item%code/='/'.or.item%repeat%first/=0) then
                        if (previous/='p') ok=.false.
                        select case(item%code)
                        case ('f','e','en','es','ex','d','g')
                        case default
                            ok=.false.
                        end select
                    end if
                end if
                if (.not.ok) return
                if (f%count==size(f%items)) then
                    allocate(more(2*f%count))
                    more(:f%count)=f%items
                    call move_alloc(more,f%items)
                end if
                id=f%count+1
                f%count=id
                if (item%code=='group'.or.item%code=='unlimited') then
                    before=data_count
                    call group(id,depth+1)
                    if (item%code=='unlimited') then
                        if (parent/=0.or.text(p:p)/=')'.or.before==data_count) ok=.false.
                    end if
                    if (.not.ok) return
                end if
                item%chars%last=p-1
                f%items(id)=item
                if (text(p:p)==')') then
                    p=p+1
                    return
                end if
                previous=item%code
                comma=text(p:p)==','
                if (comma) p=p+1
            end do
        end subroutine

        subroutine descriptor(d)
            type(format_item), intent(inout) :: d
            type(span) :: arg
            integer :: start,length,ios
            logical :: signed
            signed=index('+-',text(p:p))/=0
            if (signed.or.digit()) then
                call number(arg,.true.,.false.)
                if (.not.ok) return
                if (text(p:p)=='p') then
                    d%parameter=arg
                    d%code='p'
                    d%rule=1313
                    p=p+1
                    return
                end if
                if (signed.or.verify(text(arg%first:arg%last),'0')==0) then
                    ok=.false.
                    return
                end if
                ! Deleted H descriptor. Consume its payload verbatim,
                ! even when it contains commas, quotes or parentheses.
                if (text(p:p)=='h') then
                    read(text(arg%first:arg%last),*,iostat=ios) length
                    if (ios/=0) then
                        ok=.false.
                        return
                    end if
                    if (length>n-p) then
                        ok=.false.
                        return
                    end if
                    d%code='h'
                    d%parameter=arg
                    d%string=span(p+1,p+length)
                    p=p+length+1
                    return
                end if
                d%repeat=arg
            end if
            select case(text(p:p))
            case ('(')
                d%code='group'
                d%rule=1304
                return
            case ('*')
                d%code='unlimited'
                d%rule=1305
                p=p+1
                ok=d%repeat%first==0.and.text(p:p)=='('
                return
            case ("'",'"')
                d%code='string'
                d%rule=1322
                call literal(d%string)
                if (d%repeat%first/=0) ok=.false.
                return
            end select
            d%code=text(p:p)
            select case(text(p:p+1))
            case ('en','es','ex','dt','at','tl','tr','bn','bz','dc','dp','lz','ru','rd','rz','rn','rc','rp','ss','sp')
                d%code=text(p:p+1)
                if (d%code=='lz'.and.index('sp',text(p+2:p+2))/=0) d%code=text(p:p+2)
            end select
            if (p>n) then
                ok=.false.
                return
            end if
            p=p+len_trim(d%code)
            select case(d%code)
            case ('i','b','o','z','l','f','e','en','es','ex','g','d','a','at','dt')
                d%rule=1307
                data_count=data_count+1
                select case(d%code)
                case ('at')
                case ('a')
                    if (digit()) call number(d%width,.false.,.false.)
                case ('dt')
                    if (index('''"',text(p:p))/=0) call literal(d%string)
                    if (text(p:p)/='(') return
                    start=p+1
                    do
                        p=p+1
                        call number(arg,.true.,.false.)
                        if (.not.ok) return
                        if (text(p:p)/=',') exit
                    end do
                    d%values=span(start,p-1)
                    ok=text(p:p)==')'
                    if (ok) p=p+1
                case default
                    call number(d%width,.false.,.false.)
                    if (.not.ok.or.d%code=='l') return
                    if (text(p:p)/='.') then
                        if (index('ibozg',trim(d%code))==0) ok=.false.
                        return
                    end if
                    p=p+1
                    call number(d%digits,.false.,.false.)
                    if (text(p:p)=='e'.and.(d%code(1:1)=='e'.or.d%code=='g')) then
                        p=p+1
                        call number(d%exponent,.false.,.false.)
                    end if
                end select
                return
            case ('/',':')
                d%rule=1313
                if (d%code=='/') return
            case ('x')
                d%rule=1315
                d%parameter=d%repeat
                d%repeat=span()
                ok=d%parameter%first/=0
            case ('t','tl','tr')
                d%rule=1315
                call number(d%parameter,.false.,.true.)
            case ('bn','bz')
                d%rule=1317
            case ('dc','dp')
                d%rule=1318
            case ('lz','lzs','lzp')
                d%rule=1319
            case ('ru','rd','rz','rn','rc','rp')
                d%rule=1320
            case ('ss','sp','s')
                d%rule=1321
            case default
                ok=.false.
            end select
            if (d%repeat%first/=0) ok=.false.
        end subroutine
    end subroutine
end module
