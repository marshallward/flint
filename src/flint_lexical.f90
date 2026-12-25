! J3/24-007 clauses 6 and 7. Describe spellings without converting values.
! A part is a one-based inclusive byte range within one token spelling.
! It is never a physical edit range. Token zero means an absent part.
module flint_lexical
    use bulk_scanner, only: folded_code
    use declarations, only: spelling
    implicit none
    private
    public :: lexical_form, spelling_part, describe_token, describe_atom, defined_operator
    public :: name_rule, label_rule, intrinsic_operator_rule, defined_operator_rule
    public :: integer_rule, real_rule, character_rule, logical_rule, binary_rule, octal_rule, hex_rule
    public :: literal_length
    integer, parameter :: name_rule=603, label_rule=611, intrinsic_operator_rule=608, defined_operator_rule=609, &
        integer_rule=708, real_rule=714, character_rule=724, logical_rule=725, binary_rule=773, octal_rule=774, hex_rule=775

    type spelling_part
        integer :: token=0,first=0,last=0
    end type
    type lexical_form
        integer :: rule=0,first=0,last=0
        type(spelling_part) :: body,kind_param,exponent_letter,exponent
        integer :: radix=0,constraint=0
        logical :: extension=.false.
    end type
contains
    pure logical function letter(c)
        character, intent(in) :: c
        letter=(c>='A'.and.c<='Z').or.(c>='a'.and.c<='z')
    end function

    pure logical function digit(c)
        character, intent(in) :: c
        digit=c>='0'.and.c<='9'
    end function

    pure logical function name(s,allow_underscore) result(ok)
        character, intent(in) :: s(:)
        logical, intent(in) :: allow_underscore
        integer :: i
        ok=.false.
        if (size(s)==0) return
        if (.not.letter(s(1)).and..not.(allow_underscore.and.s(1)=='_')) return
        do i=2,size(s)
            if (.not.(letter(s(i)).or.digit(s(i)).or.s(i)=='_')) return
        end do
        ok=.true.
    end function

    ! Called after excluding intrinsic operators, logical values and .NIL.
    pure logical function defined_operator(s) result(ok)
        character, intent(in) :: s(:)
        integer :: i
        ok=.false.
        if (size(s)<3.or.size(s)>65) return
        if (s(1)/='.'.or.s(size(s))/='.') return
        do i=2,size(s)-1
            if (.not.letter(s(i))) return
        end do
        ok=.true.
    end function

    subroutine describe_token(text,lo,hi,stmt,t,form,label)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),stmt(:),t
        type(lexical_form), intent(out) :: form
        logical, optional, intent(in) :: label
        integer :: a,b,m
        if (t<1.or.t>stmt(size(stmt))) error stop 'flint_lexical: token index out of range'
        if (present(label)) then
            if (label) then
                form%first=t
                form%last=t
                associate(s=>text(lo(t)+1:hi(t)))
                    if (size(s)<1.or.size(s)>5) return
                    if (any(s<'0'.or.s>'9')) return
                    form%rule=label_rule
                    form%body=spelling_part(t,1,size(s))
                    if (all(s=='0')) form%constraint=603
                end associate
                return
            end if
        end if
        ! Some lexical tokens have two scanner entries (B '...' and
        ! .TRUE. _kind). They must belong to the same statement.
        a=1
        b=size(stmt)
        do while(b-a>1)
            m=(a+b)/2
            if (stmt(m)<t) then
                a=m
            else
                b=m
            end if
        end do
        call describe_atom(text,lo,hi,t,stmt(b),form)
    end subroutine

    ! The delimiter is doubled inside a literal. Leave non-ASCII source
    ! open: its byte count need not be the number of characters.
    integer function literal_length(text,lo,form,trimmed) result(n)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:)
        type(lexical_form), intent(in) :: form
        logical, intent(in) :: trimmed
        integer :: i,last,nonblank
        character :: quote
        n=-1
        if (form%rule/=character_rule) return
        i=lo(form%body%token)+form%body%first
        last=lo(form%body%token)+form%body%last
        quote=text(i-1)
        n=0
        nonblank=0
        do while(i<=last)
            if (iachar(text(i))>127) then
                n=-1
                return
            end if
            n=n+1
            if (text(i)/=' ') nonblank=n
            if (text(i)==quote) i=i+1
            i=i+1
        end do
        if (trimmed) n=nonblank
    end function

    subroutine describe_atom(text,lo,hi,t,last,form)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),t,last
        type(lexical_form), intent(out) :: form
        integer :: n,i,k
        character :: c
        form%first=t
        form%last=t
        n=hi(t)-lo(t)
        if (n==0) return
        form%body=spelling_part(t,1,n)
        associate(s=>text(lo(t)+1:hi(t)))
            c=s(n)
            if (c=="'".or.c=='"') then
                i=1
                do while(i<n)
                    if (s(i)==c) exit
                    i=i+1
                end do
                if (i==n) return
                if (i>1) then
                    if (s(i-1)/='_') return
                    if (.not.kind_param(t,1,i-2)) return
                end if
                form%body=spelling_part(t,i+1,n-1)
                form%rule=character_rule
                return
            end if
            if (letter(s(1)).or.s(1)=='_') then
                if (n==1.and.t<last) then
                    select case(s(1))
                    case ('b','B','o','O','z','Z')
                        k=lo(t+1)+1
                        if (text(k)=="'".or.text(k)=='"') then
                            call boz(s(1),text(k:hi(t+1)))
                            return
                        end if
                    end select
                end if
                if (.not.name(s,.true.)) return
                form%rule=name_rule
                form%extension=s(1)=='_'
                if (n>63) form%constraint=601
                return
            end if
            if (digit(s(1)).or.(s(1)=='.'.and.c/='.')) then
                call number(s)
                return
            end if
            select case(spelling(text,lo,hi,t))
            case ('.true.','.false.')
                if (t<last) then
                    if (text(lo(t+1)+1)=='_') then
                        form%last=t+1
                        if (.not.kind_param(t+1,2,hi(t+1)-lo(t+1))) return
                    end if
                end if
                form%rule=logical_rule
            case ('**','*','/','+','-','//','.eq.','==','.ne.','/=','.lt.','<','.le.','<=','.gt.','>', &
                  '.ge.','>=','.not.','.and.','.or.','.eqv.','.neqv.')
                form%rule=intrinsic_operator_rule
            case ('.nil.')
                return
            case default
                if (defined_operator(s)) form%rule=defined_operator_rule
            end select
        end associate
    contains
        logical function kind_param(token,a,b) result(ok)
            integer, intent(in) :: token,a,b
            ok=.false.
            if (b<a) return
            associate(part=>text(lo(token)+a:lo(token)+b))
                if (name(part,.false.)) then
                    if (size(part)>63) form%constraint=601
                else if (any(part<'0'.or.part>'9')) then
                    return
                end if
            end associate
            form%kind_param=spelling_part(token,a,b)
            ok=.true.
        end function

        subroutine number(s)
            character, intent(in) :: s(:)
            integer :: p,start,rule
            logical :: digits
            rule=integer_rule
            p=1
            call skip_digits(s,p)
            digits=p>1
            if (p<=n) then
                if (s(p)=='.') then
                    rule=real_rule
                    p=p+1
                    start=p
                    call skip_digits(s,p)
                    digits=digits.or.p>start
                end if
            end if
            if (.not.digits) return
            form%body%last=p-1
            if (p<=n) then
                select case(s(p))
                case ('e','E','d','D','q','Q')
                    rule=real_rule
                    form%extension=s(p)=='q'.or.s(p)=='Q'
                    form%exponent_letter=spelling_part(t,p,p)
                    p=p+1
                    if (p>n) return
                    start=p
                    if (s(p)=='-'.or.s(p)=='+') p=p+1
                    if (p>n) return
                    if (.not.digit(s(p))) return
                    call skip_digits(s,p)
                    form%exponent=spelling_part(t,start,p-1)
                    if (p<=n.and.folded_code(s(start-1))/=iachar('e')) form%constraint=721
                end select
            end if
            if (p<=n) then
                if (s(p)/='_') return
                if (.not.kind_param(t,p+1,n)) return
            end if
            form%rule=rule
        end subroutine

        subroutine boz(prefix,s)
            character, intent(in) :: prefix,s(:)
            integer :: j
            form%last=t+1
            if (size(s)<3) return
            if (s(1)/=s(size(s))) return
            select case(prefix)
            case ('b','B')
                form%radix=2
                form%rule=binary_rule
            case ('o','O')
                form%radix=8
                form%rule=octal_rule
            case ('z','Z')
                form%radix=16
                form%rule=hex_rule
            end select
            form%body=spelling_part(t+1,2,size(s)-1)
            do j=2,size(s)-1
                if (digit(s(j))) then
                    if (iachar(s(j))-iachar('0')>=form%radix) form%constraint=merge(7117,7118,form%radix==2)
                else if (form%radix/=16.or.index('abcdefABCDEF',s(j))==0) then
                    form%rule=0
                    return
                end if
            end do
        end subroutine
    end subroutine

    pure subroutine skip_digits(s,p)
        character, intent(in) :: s(:)
        integer, intent(inout) :: p
        do while(p<=size(s))
            if (.not.digit(s(p))) exit
            p=p+1
        end do
    end subroutine
end module
