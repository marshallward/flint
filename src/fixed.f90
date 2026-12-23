! Fixed source form. Physical records are never rewritten. Assemble one
! statement at a time, retaining the origin of each nonblank character.
module fixed_source
    use iso_fortran_env, only: int8,error_unit
    use bulk_scanner, only: scan_file,bom,blank,code_token,space_gap,comment,directive,newline, &
        separator,continuation_mark,signature,opaque,inactive_bit,sequence_field,initial_mark,folded_code
    use continuations, only: joined_tokens
    implicit none
    private
    public :: scan_fixed
    character(*), parameter :: digits='0123456789', letters='abcdefghijklmnopqrstuvwxyz_'
contains
    subroutine scan_fixed(path,text,mask,standard,width,ends,kinds,lo,hi,hash,stmt,joined,counts,ok)
        integer, intent(in) :: width
        character(*), intent(in) :: path
        character, intent(in) :: text(:)
        character, optional, intent(in) :: mask(:)
        logical, intent(in) :: standard
        integer, intent(out) :: ends(:),lo(:),hi(:),hash(:),stmt(:),counts(:)
        integer(int8), intent(out) :: kinds(:)
        type(joined_tokens), intent(out) :: joined
        logical, intent(out) :: ok
        ! A distinguished first byte keeps adjacent tokens separate when
        ! compressing the physical categories into lexeme ends.
        integer(int8), parameter :: start_token=32
        integer(int8), allocatable :: category(:)
        character(:), allocatable :: buf,key
        integer, allocatable :: origin(:),bounds(:)
        logical, allocatable :: cut(:)
        integer :: m,n,nt,ns,nr,a,b,e,i,j,p,last,label,remain,capacity,line,previous,first_line
        character :: quote,c
        logical :: continued,splice,disabled

        ok=.true.
        m=size(text)
        allocate(category(m),source=space_gap)
        allocate(joined%source_hi(m),joined%source_lo(m),joined%text(m))
        joined%text=text
        capacity=0
        n=0
        nt=0
        ns=0
        label=0
        previous=0
        quote=' '
        remain=0
        splice=.false.
        line=0
        first_line=1
        a=1
        if (m>=3) then
            if (transfer(text(:3),bom)==bom) then
                category(:3)=signature
                a=4
            end if
        end if
        do while(a<=m)
            line=line+1
            b=a
            do while(b<=m)
                if (text(b)==achar(10).or.text(b)==achar(13)) exit
                b=b+1
            end do
            e=min(b+1,m+1)
            if (b<m) then
                if (text(b)==achar(13).and.text(b+1)==achar(10)) e=e+1
            end if
            category(b:e-1)=newline
            call record()
            if (.not.ok) return
            a=e
        end do
        call finish()
        if (.not.ok) return
        stmt(ns+1)=nt
        nr=0
        i=1
        do while(i<=m)
            nr=nr+1
            kinds(nr)=merge(code_token,category(i),category(i)==start_token)
            j=i+1
            do while(j<=m)
                if (kinds(nr)==separator.or.category(j)/=kinds(nr)) exit
                if (iand(kinds(nr),inactive_bit-1_int8)==newline) then
                    if (text(j-1)/=achar(13).or.text(j)/=achar(10)) exit
                end if
                j=j+1
            end do
            ends(nr)=j-1
            i=j
        end do
        counts(1:4)=[count(kinds(:nr)==code_token),ns,0,nr]
    contains
        subroutine record()
            integer :: field,mark,col,limit
            disabled=.false.
            if (present(mask)) disabled=mask(a)/=achar(0)
            p=a
            do while(p<b)
                if (index(blank,text(p))==0) exit
                p=p+1
            end do
            if (splice.or.(p<b.and.p/=a+5.and.text(min(p,m))=='#')) then
                if (splice) p=a
                category(p:b-1)=directive
                splice=.false.
                if (b>a) splice=text(b-1)==achar(92)
                return
            end if
            if (disabled) then
                category(a:b-1)=opaque+inactive_bit
                category(b:e-1)=newline+inactive_bit
                return
            end if
            if (p==b) return
            if (index('Cc*!',text(a))/=0.or.(p<a+5.and.text(p)=='!')) then
                category(a:b-1)=comment
                return
            end if
            mark=a+5
            field=a+6
            continued=.false.
            ! Tab format: a tab in columns 1..6 advances to the statement
            ! field; only a following nonzero digit is a continuation.
            do i=a,min(mark,b-1)
                if (text(i)/=achar(9)) cycle
                mark=i
                field=i+1
                if (field<b) then
                    if (index('123456789',text(field))/=0) then
                        continued=.true.
                        category(field)=continuation_mark
                        field=field+1
                    end if
                end if
                exit
            end do
            if (field==a+6.and.mark==a+5.and.mark<b) then
                if (text(mark)=='0') then
                    category(mark)=initial_mark
                else if (index(blank,text(mark))==0) then
                    continued=.true.
                    category(mark)=continuation_mark
                end if
            end if
            limit=b-1
            if (width/=0) limit=field+width-7
            last=min(b-1,limit)
            category(last+1:b-1)=sequence_field
            if (p>last) return
            if (text(p)=='!'.and..not.continued) then
                category(p:b-1)=comment
                return
            end if
            if (.not.continued) then
                call finish()
                if (.not.ok) return
                first_line=line
            else if (n==0) then
                call fail('orphan fixed-form continuation')
                return
            end if
            call reserve(n+max(6,limit-field+7))
            do i=a,min(mark-1,b-1)
                if (index(blank,text(i))/=0) cycle
                if (index(digits,text(i))==0.or.continued) then
                    call fail('invalid fixed-form label field')
                    return
                end if
                call put(text(i),i)
                label=n
            end do
            do i=field,last
                c=text(i)
                if (remain>0) then
                    call payload(c,i)
                else if (quote/=' ') then
                    call put(c,i)
                    key(n:n)='@'
                    if (c==quote) quote=' '
                else if (c=='!') then
                    category(i:last)=comment
                    return
                else if (c==';') then
                    category(i)=separator
                    call finish()
                    if (.not.ok) return
                else if (index(blank,c)==0) then
                    call put(c,i)
                    if (c=="'".or.c=='"') then
                        quote=c
                        key(n:n)='@'
                    else if (c=='h'.or.c=='H') then
                        call hollerith()
                    end if
                end if
            end do
            ! Implicit blanks are part of a continued literal only. They
            ! have no physical bytes and must never become edit bounds.
            do col=last+1,limit
                if (remain>0) then
                    call payload(' ',0)
                else if (quote/=' ') then
                    call put(' ',0)
                    key(n:n)='@'
                else
                    exit
                end if
            end do
        end subroutine

        subroutine reserve(required)
            integer, intent(in) :: required
            character(:), allocatable :: tmp
            integer, allocatable :: map(:)
            if (capacity>=required) return
            capacity=max(required,2*capacity,256)
            allocate(character(capacity) :: tmp)
            if (n>0) tmp(:n)=buf(:n)
            call move_alloc(tmp,buf)
            allocate(character(capacity) :: tmp)
            if (n>0) tmp(:n)=key(:n)
            call move_alloc(tmp,key)
            allocate(map(capacity))
            if (n>0) map(:n)=origin(:n)
            call move_alloc(map,origin)
            if (allocated(bounds)) deallocate(bounds,cut)
            allocate(bounds(2*capacity+1),cut(0:capacity))
        end subroutine

        subroutine put(ch,pos)
            character, intent(in) :: ch
            integer, intent(in) :: pos
            n=n+1
            buf(n:n)=ch
            key(n:n)=achar(folded_code(ch))
            origin(n)=pos
            if (pos>0) category(pos)=code_token
        end subroutine

        subroutine hollerith()
            integer :: k,h,ios
            k=n-1
            do while(k>label)
                if (index(digits,key(k:k))==0) exit
                k=k-1
            end do
            if (k==n-1.or.k<=label) return
            if (index('(,=/+',key(k:k))==0) return
            read(key(k+1:n-1),*,iostat=ios) h
            if (ios/=0) return
            if (h<=0) return
            remain=h
            key(k+1:n)=repeat('~',n-k)
        end subroutine

        subroutine payload(ch,pos)
            character, intent(in) :: ch
            integer, intent(in) :: pos
            call put(ch,pos)
            key(n:n)='~'
            remain=remain-1
        end subroutine

        integer function scan_field(chars,length)
            integer, intent(in) :: length
            character, intent(in) :: chars(length)
            scan_field=scan_file(chars,bounds)
        end function

        subroutine finish()
            integer :: l,r,t,k,h,u,v,x,y,number
            character, allocatable :: larger(:)
            if (n==0) return
            if (quote/=' '.or.remain>0) then
                call fail('unterminated fixed-form literal')
                return
            end if
            ns=ns+1
            stmt(ns)=nt
            cut(:n)=.false.
            cut(label)=.true.
            cut(n)=.true.
            call boundaries(key(:n),label+1,cut)
            ! Let the shared scanner resolve numbers, dotted operators,
            ! strings etc. A Hollerith field is one opaque literal.
            l=1
            do while(l<=n)
                r=l
                if (key(l:l)=='~') then
                    do while(r<n)
                        if (key(r+1:r+1)/='~') exit
                        r=r+1
                    end do
                    number=1
                    bounds(1)=r-l+1
                else
                    do while(r<n)
                        if (cut(r).or.key(r+1:r+1)=='~') exit
                        r=r+1
                    end do
                    number=scan_field(buf(l:r),r-l+1)
                    if (number<1) then
                        call fail('invalid fixed-form statement')
                        return
                    end if
                end if
                u=l
                do t=1,number
                    v=l+bounds(t)-1
                    x=origin(u)
                    y=v
                    do while(y>u)
                        if (origin(y)>0) exit
                        y=y-1
                    end do
                    if (x==0.or.v<u) then
                        call fail('invalid fixed-form token')
                        return
                    end if
                    nt=nt+1
                    category(x)=start_token
                    joined%source_lo(nt)=x-1
                    joined%source_hi(nt)=origin(y)
                    lo(nt)=max(previous,x-1)
                    hi(nt)=lo(nt)+v-u+1
                    previous=hi(nt)
                    if (previous>size(joined%text)) then
                        allocate(larger(max(previous,2*size(joined%text))))
                        larger(:lo(nt))=joined%text(:lo(nt))
                        larger(lo(nt)+1:)=' '
                        call move_alloc(larger,joined%text)
                    end if
                    joined%text(lo(nt)+1:hi(nt))=transfer(buf(u:v),' ',v-u+1)
                    h=0
                    if (index(letters,key(u:u))/=0) then
                        do k=u,v
                            h=ieor(ishftc(h,5),iachar(key(k:k)))
                        end do
                        if (h==0) h=1
                    else if (standard.and.index(digits//'.',key(u:u))/=0) then
                        k=scan(key(u:v),'q_')
                        if (k>1) then
                            if (key(u+k-1:u+k-1)=='q'.and.index(digits,key(u:u)) + index(digits,key(u+1:u+1))>0) then
                                call fail('Q exponent is a nonstandard Fortran extension')
                                return
                            end if
                        end if
                    end if
                    hash(nt)=h
                    u=v+1
                end do
                l=r+1
            end do
            label=0
            n=0
        end subroutine

        subroutine fail(message)
            character(*), intent(in) :: message
            write(error_unit,'(a,i0,2a)') path//':',first_line,': ',message
            ok=.false.
        end subroutine
    end subroutine

    ! Blanks cannot delimit names in fixed form. Split only in grammatical
    ! positions where a keyword is expected. Literal contents are masked.
    subroutine boundaries(s,start,cut)
        character(*), intent(in) :: s
        integer, intent(in) :: start
        logical, intent(inout) :: cut(0:)
        character(20), parameter :: heads(*)=[character(20) :: &
            'program','module','submodule','subroutine','function','procedure','interface','abstract', &
            'recursive','non_recursive','pure','impure','elemental','blockdata','block','contains', &
            'endprogram','endmodule','endsubmodule','endsubroutine','endfunction','endprocedure','endinterface', &
            'endblockdata','endblock','endtype','endselect','endwhere','endforall','enddo','endif','endassociate', &
            'endcritical','endteam','endenum','endenumeration','endfile','integer','real','complex','logical', &
            'doubleprecision','doublecomplex','byte','character','type','class','typeof','classof', &
            'implicit','use','import','include', &
            'data','dimension','parameter','common','save','equivalence','namelist','external','intrinsic', &
            'public','private','protected','optional','intent','value','target','allocatable','pointer','volatile', &
            'asynchronous','bind','codimension','contiguous','generic','final','enumerator','entry', &
            'if','else','elseif','elsewhere','where','forall','do','selectcase','selecttype','selectrank', &
            'case','rank','cycle','exit','call','return','stop','errorstop','goto','assign','pause', &
            'print','read','write','rewind','backspace','close','open','inquire','flush','wait','format', &
            'allocate','deallocate','nullify','associate','critical','changeteam','syncall','syncimages', &
            'syncmemory','syncteam','formteam','eventpost','eventwait','failimage']
        integer :: p,i,j,k,n,eq,comma,depth,colon,group,which,width
        logical :: header
        n=len(s)
        p=start
        do while(p<=n)
            i=p
            do while(i<=n)
                if (index(letters//digits,s(i:i))==0) exit
                i=i+1
            end do
            if (i<n) then
                if (s(i:i)==':'.and.s(i+1:i+1)/=':') then
                    p=i+1
                    cycle
                end if
            end if
            depth=0
            eq=0
            comma=0
            colon=0
            group=0
            do j=p,n
                select case(s(j:j))
                case('(','[')
                    depth=depth+1
                case(')',']')
                    depth=depth-1
                    if (depth==0.and.group==0) group=j
                case('=')
                    if (depth==0.and.eq==0) eq=j
                case(',')
                    if (depth==0) comma=j
                case(':')
                    if (depth==0.and.colon==0) colon=j
                end select
            end do
            ! A single-line action needs its own assignment test. IF(I)=X
            ! and WHERE(M)%X=Y are still designators.
            header=starts('if(').or.starts('where(').or.starts('forall(')
            if (header.and.group>0.and.group<n) then
                if (index(letters//digits,s(group+1:group+1))/=0) then
                    p=group+1
                    cycle
                end if
            end if
            if (eq>0.and.(colon==0.or.colon>eq)) then
                if (.not.starts('do').or.comma<eq) return
            end if
            width=0
            which=0
            do j=1,size(heads)
                k=len_trim(heads(j))
                if (k<=width.or.p+k-1>n) cycle
                if (s(p:p+k-1)/=heads(j)) cycle
                width=k
                which=j
            end do
            if (which==0) return
            cut(p+width-1)=.true.
            p=p+width
            if (p>n) return
            select case(heads(which))
            case('abstract','recursive','non_recursive','pure','impure','elemental')
                cycle
            case('module')
                if (starts('procedure').or.starts('subroutine')) cycle
                if (index(s(p:),'(')>0) cycle
            case('integer','logical','real','complex','doubleprecision','character','type','class','doublecomplex')
                if (s(p:p)=='('.and.group>=p) then
                    p=group+1
                else if (s(p:p)=='*') then
                    p=p+1
                    call skip_number()
                end if
                if (function_prefix()) cycle
                if (heads(which)=='class'.and.starts('default')) cut(p+6)=.true.
            case('do')
                call skip_number()
            case('assign')
                call skip_number()
                if (starts('to')) cut(p+1)=.true.
            case('case','rank')
                if (starts('default')) cut(p+6)=.true.
            case('elseif')
                if (group>0.and.group+4<=n) cut(group+4)=.true.
            end select
            return
        end do
    contains
        ! FUNCTION needs a name and dummy argument list. In particular,
        ! INTEGER FUNCTION_TABLE(3) declares an array.
        logical function function_prefix()
            integer :: a
            function_prefix=.false.
            if (.not.(starts('function').or.starts('recursive').or.starts('non_recursive').or. &
                      starts('pure').or.starts('impure').or.starts('elemental').or.starts('module'))) return
            a=index(s(p:),'function')
            if (a==0) return
            a=p+a+7
            if (a>=n) return
            if (index(letters(:26),s(a:a))==0) return
            do while(a<n)
                if (index(letters//digits,s(a:a))==0) exit
                a=a+1
            end do
            if (a<n) function_prefix=s(a:a)=='('.and.index(letters//')*',s(a+1:a+1))>0
        end function

        logical function starts(word)
            character(*), intent(in) :: word
            starts=p+len(word)-1<=n
            if (starts) starts=s(p:p+len(word)-1)==word
        end function
        subroutine skip_number()
            do while(p<=n)
                if (index(digits,s(p:p))==0) exit
                p=p+1
            end do
            cut(p-1)=.true.
        end subroutine
    end subroutine
end module
