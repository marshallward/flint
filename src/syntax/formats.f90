! J3/24-007 R1301-R1322. FORMAT has its own boundaries: e.g. a single
! token PE12 can straddle a scale factor and the next edit descriptor.
module format_syntax
    use bulk_scanner, only: lower
    use declarations, only: span
    use semantic_views, only: semantic_source
    implicit none
    private
    public :: format_spec, format_item, read_format
    ! The first five entries have their own grammar. The rest are
    ! literal descriptor prefixes grouped by length for longest match.
    integer, parameter, public :: fmt_group=1, fmt_unlimited=2, fmt_string=3, fmt_h=4, fmt_p=5, &
        fmt_i=6, fmt_b=7, fmt_o=8, fmt_z=9, fmt_l=10, fmt_f=11, fmt_e=12, fmt_g=13, fmt_d=14, &
        fmt_a=15, fmt_slash=16, fmt_colon=17, fmt_x=18, fmt_t=19, fmt_s=20, &
        fmt_en=21, fmt_es=22, fmt_ex=23, fmt_dt=24, fmt_at=25, fmt_tl=26, fmt_tr=27, fmt_bn=28, &
        fmt_bz=29, fmt_dc=30, fmt_dp=31, fmt_lz=32, fmt_ru=33, fmt_rd=34, fmt_rz=35, fmt_rn=36, &
        fmt_rc=37, fmt_rp=38, fmt_ss=39, fmt_sp=40, fmt_lzs=41, fmt_lzp=42
    character(9), parameter, public :: format_label(*) = [character(9) :: &
        'group','unlimited','string','h','p', &
        'i','b','o','z','l','f','e','g','d','a','/',':','x','t','s', &
        'en','es','ex','dt','at','tl','tr','bn','bz','dc','dp','lz','ru','rd','rz','rn','rc','rp','ss','sp', &
        'lzs','lzp']
    type format_item
        integer :: code=0,rule=0,parent=0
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
    pure integer function descriptor_code(prefix) result(code)
        character(3), intent(in) :: prefix
        integer, parameter :: first(*)=[fmt_i,fmt_en,fmt_lzs], last(*)=[fmt_s,fmt_sp,fmt_lzp]
        integer :: width, slot

        code=0
        do width=3,1,-1
            slot=findloc(format_label(first(width):last(width)),prefix(:width),dim=1)
            if (slot==0) cycle
            code=first(width)+slot-1
            return
        end do
    end function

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
            integer :: previous
            integer :: id,before
            logical :: comma
            if (depth>64) then
                ok=.false.
                return
            end if
            p=p+1
            previous=0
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
                if (.not.comma.and.previous/=fmt_slash.and.previous/=fmt_colon.and.item%code/=fmt_colon) then
                    if (item%code/=fmt_slash.or.item%repeat%first/=0) then
                        if (previous/=fmt_p) ok=.false.
                        select case(item%code)
                        case (fmt_f,fmt_e,fmt_en,fmt_es,fmt_ex,fmt_d,fmt_g)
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
                if (item%code==fmt_group.or.item%code==fmt_unlimited) then
                    before=data_count
                    call group(id,depth+1)
                    if (item%code==fmt_unlimited) then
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
                    d%code=fmt_p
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
                    d%code=fmt_h
                    d%parameter=arg
                    d%string=span(p+1,p+length)
                    p=p+length+1
                    return
                end if
                d%repeat=arg
            end if
            select case(text(p:p))
            case ('(')
                d%code=fmt_group
                d%rule=1304
                return
            case ('*')
                d%code=fmt_unlimited
                d%rule=1305
                p=p+1
                ok=d%repeat%first==0.and.text(p:p)=='('
                return
            case ("'",'"')
                d%code=fmt_string
                d%rule=1322
                call literal(d%string)
                if (d%repeat%first/=0) ok=.false.
                return
            end select
            if (p>n) then
                ok=.false.
                return
            end if
            d%code=descriptor_code(text(p:p+2))
            if (d%code==0) then
                p=p+1
                ok=.false.
                return
            end if
            p=p+len_trim(format_label(d%code))
            select case(d%code)
            case (fmt_i,fmt_b,fmt_o,fmt_z,fmt_l,fmt_f,fmt_e,fmt_en,fmt_es,fmt_ex,fmt_g,fmt_d,fmt_a,fmt_at,fmt_dt)
                d%rule=1307
                data_count=data_count+1
                select case(d%code)
                case (fmt_at)
                case (fmt_a)
                    if (digit()) call number(d%width,.false.,.false.)
                case (fmt_dt)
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
                    if (.not.ok.or.d%code==fmt_l) return
                    if (text(p:p)/='.') then
                        if (.not.any(d%code==[fmt_i,fmt_b,fmt_o,fmt_z,fmt_g])) ok=.false.
                        return
                    end if
                    p=p+1
                    call number(d%digits,.false.,.false.)
                    if (text(p:p)=='e'.and.any(d%code==[fmt_e,fmt_en,fmt_es,fmt_ex,fmt_g])) then
                        p=p+1
                        call number(d%exponent,.false.,.false.)
                    end if
                end select
                return
            case (fmt_slash,fmt_colon)
                d%rule=1313
                if (d%code==fmt_slash) return
            case (fmt_x)
                d%rule=1315
                d%parameter=d%repeat
                d%repeat=span()
                ok=d%parameter%first/=0
            case (fmt_t,fmt_tl,fmt_tr)
                d%rule=1315
                call number(d%parameter,.false.,.true.)
            case (fmt_bn,fmt_bz)
                d%rule=1317
            case (fmt_dc,fmt_dp)
                d%rule=1318
            case (fmt_lz,fmt_lzs,fmt_lzp)
                d%rule=1319
            case (fmt_ru,fmt_rd,fmt_rz,fmt_rn,fmt_rc,fmt_rp)
                d%rule=1320
            case (fmt_ss,fmt_sp,fmt_s)
                d%rule=1321
            case default
                ok=.false.
            end select
            if (d%repeat%first/=0) ok=.false.
        end subroutine
    end subroutine
end module
