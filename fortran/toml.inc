! TOML 1.0 lexical routines for format_config. Normalize CRLF once and
! append a newline sentinel so even a final comment has a terminator.
subroutine normalize()
    integer :: i,j,b,remaining,lo,hi
    allocate(character(len(input)+1) :: src)
    remaining=0
    n=0
    do i=1,len(input)
        b=iachar(input(i:i))
        if (remaining>0) then
            if (b<lo.or.b>hi) call fail('invalid UTF-8')
            remaining=remaining-1
            lo=128
            hi=191
        else if (b>=128) then
            ! Reject overlong sequences, surrogates and values above U+10FFFF.
            if (b<194.or.b>244) call fail('invalid UTF-8')
            remaining=1
            if (b>=224) remaining=2
            if (b>=240) remaining=3
            lo=128
            hi=191
            if (b==224) lo=160
            if (b==237) hi=159
            if (b==240) lo=144
            if (b==244) hi=143
        else if (b==13) then
            j=i+1
            if (j>len(input)) call fail('bare carriage return')
            if (input(j:j)/=lf) call fail('bare carriage return')
            cycle
        else if (b==10) then
            line=line+1
        else if ((b<32.and.b/=9).or.b==127) then
            call fail('invalid control character')
        end if
        n=n+1
        src(n:n)=input(i:i)
    end do
    if (remaining/=0) call fail('truncated UTF-8')
    src(n+1:)=lf
    n=n+1
    line=1
end subroutine

function key_part() result(key)
    character(:), allocatable :: key
    integer :: first
    call spaces(.false.)
    if (src(p:p)=='"'.or.src(p:p)=="'") then
        key=quoted(.false.)
    else
        first=p
        do while(index('abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-',src(p:p))/=0)
            p=p+1
        end do
        if (p==first) call fail('expected a key')
        key=src(first:p-1)
    end if
    call spaces(.false.)
end function

integer function digit(c)
    character, intent(in) :: c
    digit=index('0123456789abcdef',c)-1
    if (digit<0) digit=index('0123456789ABCDEF',c)-1
end function

integer function positive_integer() result(value)
    integer :: base,d
    base=10
    if (src(p:p)=='0') then
        select case(src(p+1:p+1))
        case ('b')
            base=2
        case ('o')
            base=8
        case ('x')
            base=16
        case default
            call fail('expected positive integer without leading zeros')
        end select
        p=p+2
    else
        if (src(p:p)=='+') p=p+1
        if (src(p:p)=='0') call fail('expected positive integer without leading zeros')
    end if
    value=0
    do
        d=digit(src(p:p))
        if (d<0.or.d>=base) call fail('expected integer digit')
        ! Leave room for the default continuation width of twice the indent.
        if (value>(shiftr(huge(value),1)-d)/base) call fail('width too large')
        value=base*value+d
        p=p+1
        if (src(p:p)=='_') then
            p=p+1
        else if (digit(src(p:p))<0) then
            exit
        end if
    end do
    if (value==0) call fail('expected positive integer')
end function

function quoted(allow_multi) result(value)
    logical, intent(in) :: allow_multi
    character(:), allocatable :: value
    character :: q,c
    logical :: multi
    integer :: first,count
    q=src(p:p)
    if (q/='"'.and.q/="'") call fail('expected string')
    multi=.false.
    if (allow_multi.and.p+2<=n) multi=src(p:p+2)==repeat(q,3)
    p=p+merge(3,1,multi)
    if (multi.and.src(p:p)==lf) then
        line=line+1
        p=p+1
    end if
    value=''
    first=p
    do while(p<n)
        c=src(p:p)
        if (c==q) then
            count=1
            if (multi) then
                do while(src(p+count:p+count)==q)
                    count=count+1
                    if (count>5) call fail('too many quotes')
                end do
                if (count<3) then
                    p=p+count
                    cycle
                end if
            end if
            p=p+count
            value=value//src(first:p-merge(3,1,multi)-1)
            return
        else if (c==lf) then
            if (.not.multi) call fail('newline in single-line string')
            line=line+1
        else if (q=='"'.and.c==slash) then
            value=value//src(first:p-1)
            p=p+1
            c=src(p:p)
            select case(c)
            case ('"',slash)
                value=value//c
            case ('b','t','n','f','r')
                value=value//achar(index('btn fr',c)+7)
            case ('u','U')
                value=value//unicode_escape(merge(4,8,c=='u'))
            case (' ',tab,lf)
                if (.not.multi) call fail('invalid string escape')
                do while(src(p:p)==' '.or.src(p:p)==tab)
                    p=p+1
                end do
                if (src(p:p)/=lf) call fail('expected newline after backslash')
                do while(p<n)
                    if (index(' '//tab//lf,src(p:p))==0) exit
                    if (src(p:p)==lf) line=line+1
                    p=p+1
                end do
                first=p
                cycle
            case default
                call fail('invalid string escape')
            end select
            first=p+1
        end if
        p=p+1
    end do
    call fail('unterminated string')
end function

function unicode_escape(width) result(bytes)
    integer, intent(in) :: width
    character(:), allocatable :: bytes
    integer :: i,d,cp,lead
    cp=0
    do i=1,width
        p=p+1
        d=digit(src(p:p))
        if (d<0) call fail('expected hexadecimal Unicode escape')
        cp=16*cp+d
        if (cp>1114111) call fail('Unicode escape out of range')
    end do
    if (cp>=55296.and.cp<=57343) call fail('invalid Unicode surrogate')
    if (cp<128) then
        bytes=achar(cp)
        return
    end if
    lead=192
    if (cp>=2048) lead=224
    if (cp>=65536) lead=240
    bytes=''
    do while(cp>=256-lead)
        bytes=achar(128+iand(cp,63))//bytes
        cp=shiftr(cp,6)
    end do
    bytes=achar(lead+cp)//bytes
end function
