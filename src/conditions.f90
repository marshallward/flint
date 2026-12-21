! Integer condition evaluator for source selection, not Fortran token expansion.
module conditions
    use iso_fortran_env, only: int64
    use bulk_scanner, only: bucket
    implicit none
    private
    public :: environment, macro, identifier, evaluate, whitespace, argument, arguments
    character(*), parameter :: whitespace = ' ' // achar(9) // achar(13)
    character(*), parameter :: letters = 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz_'
    character(*), parameter :: digits = '0123456789'

    type macro
        character(:), allocatable :: name, replacement
        logical :: function_like=.false.
    end type
    type argument
        character(:), allocatable :: text
    end type
    type buffer
        character(:), allocatable :: data
        integer :: used=0
    end type
    type environment
        type(macro), allocatable :: items(:)
        integer, allocatable :: head(:),next(:)
        integer :: used = 0
    contains
        procedure :: lookup, define, undefine
    end type
contains
    integer function identifier(s) result(n)
        character(*), intent(in) :: s
        n = 0
        if (len(s) == 0) return
        if (index(letters,s(1:1)) == 0) return
        n = verify(s, letters//digits)-1
        if (n < 0) n = len(s)
    end function

    integer function lookup(env, name) result(i)
        class(environment), intent(in) :: env
        character(*), intent(in) :: name
        i=0
        if (env%used==0) return
        i=env%head(bucket(name,size(env%head)))
        do while(i/=0)
            if (env%items(i)%name == name) return
            i=env%next(i)
        end do
    end function

    subroutine link(env,i)
        class(environment), intent(inout) :: env
        integer, intent(in) :: i
        integer :: h
        h=bucket(env%items(i)%name,size(env%head))
        env%next(i)=env%head(h)
        env%head(h)=i
    end subroutine

    subroutine unlink(env,i)
        class(environment), intent(inout) :: env
        integer, intent(in) :: i
        integer :: h,j
        h=bucket(env%items(i)%name,size(env%head))
        j=env%head(h)
        if (j==i) then
            env%head(h)=env%next(i)
        else
            do while(env%next(j)/=i)
                j=env%next(j)
            end do
            env%next(j)=env%next(i)
        end if
    end subroutine

    subroutine undefine(env, name)
        class(environment), intent(inout) :: env
        character(*), intent(in) :: name
        integer :: i
        i = env%lookup(name)
        if (i == 0) return
        call unlink(env,i)
        if (i /= env%used) then
            call unlink(env,env%used)
            env%items(i) = env%items(env%used)
            call link(env,i)
        end if
        env%items(env%used)=macro()
        env%used = env%used-1
    end subroutine

    subroutine define(env, name, replacement,slot)
        class(environment), intent(inout) :: env
        character(*), intent(in) :: name, replacement
        integer, optional, intent(out) :: slot
        type(macro), allocatable :: larger(:)
        integer :: i
        i = env%lookup(name)
        if (i == 0) then
            if (.not. allocated(env%items)) allocate(env%items(32))
            if (env%used == size(env%items)) then
                allocate(larger(2*env%used))
                larger(:env%used) = env%items
                call move_alloc(larger, env%items)
                deallocate(env%head,env%next)
            end if
            if (.not.allocated(env%head)) then
                allocate(env%head(2*size(env%items)+1),env%next(size(env%items)),source=0)
                do i=1,env%used
                    call link(env,i)
                end do
            end if
            env%used = env%used+1
            i = env%used
            env%items(i)%name = name
            call link(env,i)
        end if
        ! Whitespace between a name and '(' distinguishes an object macro
        ! from a parameter list. Resolve identifiers at use, not definition.
        env%items(i)%function_like = index(replacement,'(')==1
        env%items(i)%replacement = trim(adjustl(replacement))
        if (present(slot)) slot=i
    end subroutine

    ! Return one preprocessing token, retaining multi-character operators.
    subroutine next_token(text,pos,a,b)
        character(*), intent(in) :: text
        integer, intent(inout) :: pos
        integer, intent(out) :: a,b
        integer :: n
        do while(pos<=len(text))
            if (index(whitespace,text(pos:pos))==0) exit
            pos=pos+1
        end do
        a=pos
        b=a-1
        if (a>len(text)) return
        n=identifier(text(a:))
        if (index(digits,text(a:a))>0) then
            n=verify(text(a:),digits//letters)-1
            if (n<0) n=len(text)-a+1
        else if (a<len(text)) then
            select case(text(a:a+1))
            case ('&&','||','==','!=','>=','<=','<<','>>')
                n=2
            end select
        end if
        b=a+max(n,1)-1
        pos=b+1
    end subroutine

    ! Both formal and actual arguments are comma-delimited at depth one.
    subroutine arguments(text,pos,args,ok)
        character(*), intent(in) :: text
        integer, intent(inout) :: pos
        type(argument), allocatable, intent(out) :: args(:)
        logical, intent(out) :: ok
        integer :: start,depth,i,n,pass
        ok=.false.
        do pass=1,2
            start=pos+1
            depth=1
            n=0
            do i=start,len(text)
                select case(text(i:i))
                case ('(')
                    depth=depth+1
                    cycle
                case (')')
                    depth=depth-1
                    if (depth/=0) cycle
                    if (n==0.and.verify(text(start:i-1),whitespace)==0) exit
                case (',')
                    if (depth/=1) cycle
                case default
                    cycle
                end select
                n=n+1
                if (pass==2) args(n)%text=trim(adjustl(text(start:i-1)))
                start=i+1
                if (depth==0) exit
            end do
            if (depth/=0.or.n>256) return
            if (pass==1) allocate(args(n))
        end do
        pos=i+1
        ok=.true.
    end subroutine

    ! Substitute token sequences rather than eagerly computing macro values:
    ! e.g. a definition of 1+2 used as N*3 must evaluate as 1+2*3.
    subroutine expand_condition(env,input,out,ok)
        type(environment), intent(in) :: env
        character(*), intent(in) :: input
        type(buffer), intent(out) :: out
        logical, intent(out) :: ok
        logical :: disabled(env%used)
        integer :: budget
        disabled=.false.
        budget=1048576
        ok=.true.
        call expand(input,out,0)
    contains
        subroutine append(dest,word)
            type(buffer), intent(inout) :: dest
            character(*), intent(in) :: word
            character(:), allocatable :: larger
            integer :: last
            if (.not.ok) return
            budget=budget-len(word)-1
            if (budget<0) then
                ok=.false.
                return
            end if
            last=dest%used+len(word)+1
            if (.not.allocated(dest%data)) allocate(character(max(64,last)) :: dest%data)
            if (last>len(dest%data)) then
                allocate(character(max(2*len(dest%data),last)) :: larger)
                larger(:dest%used)=dest%data(:dest%used)
                call move_alloc(larger,dest%data)
            end if
            dest%data(dest%used+1:last)=word//' '
            dest%used=last
        end subroutine

        ! Follow simple aliases before consuming a call's argument list.
        ! Leave cycles to normal expansion with recursion suppression.
        integer function function_target(first) result(target)
            integer, intent(in) :: first
            integer :: i,j
            target=first
            i=first
            do j=1,min(64,env%used)
                if (i==0) return
                if (disabled(i)) return
                associate(m=>env%items(i))
                    if (m%function_like) then
                        target=i
                        return
                    end if
                    if (identifier(m%replacement)/=len(m%replacement)) return
                    i=env%lookup(m%replacement)
                end associate
            end do
        end function

        recursive subroutine expand(text,dest,depth)
            character(*), intent(in) :: text
            type(buffer), intent(inout) :: dest
            integer, intent(in) :: depth
            integer :: pos,a,b,i,q,x,y
            type(buffer) :: body
            if (depth>64) ok=.false.
            pos=1
            do while(ok)
                call next_token(text,pos,a,b)
                if (b<a) exit
                if (text(a:b)=='defined') then
                    ! The operand is a name even if that name is a macro.
                    call append(dest,'defined')
                    call next_token(text,pos,x,y)
                    if (text(x:y)=='(') then
                        call append(dest,'(')
                        call next_token(text,pos,x,y)
                    end if
                    call append(dest,text(x:y))
                    cycle
                end if
                i=0
                if (index(letters,text(a:a))>0) i=env%lookup(text(a:b))
                if (i>0) then
                    if (disabled(i)) i=0
                end if
                if (i==0) then
                    call append(dest,text(a:b))
                    cycle
                end if
                q=pos
                call next_token(text,q,x,y)
                if (text(x:y)=='(') i=function_target(i)
                associate(m=>env%items(i))
                    if (m%function_like) then
                        if (text(x:y)/='(') then
                            ! An argument may supply the function name to
                            ! another macro. Only the final parser maps bare
                            ! identifiers to zero.
                            call append(dest,text(a:b))
                            cycle
                        end if
                        pos=x
                        call substitute(m%replacement,text,pos,body,depth)
                        if (.not.ok) return
                        disabled(i)=.true.
                        if (body%used>0) call expand(body%data(:body%used),dest,depth+1)
                        disabled(i)=.false.
                    else if (len(m%replacement)==0) then
                        ! Flint accepts empty feature flags in #if.
                        call append(dest,'1')
                    else
                        disabled(i)=.true.
                        call expand(m%replacement,dest,depth+1)
                        disabled(i)=.false.
                    end if
                end associate
            end do
        end subroutine

        recursive subroutine substitute(def,text,pos,body,depth)
            character(*), intent(in) :: def,text
            integer, intent(inout) :: pos
            integer, intent(in) :: depth
            type(buffer), intent(out) :: body
            type(argument), allocatable :: formal(:),actual(:)
            type(buffer), allocatable :: values(:)
            integer :: p,j,a,b
            p=1
            call arguments(def,p,formal,ok)
            if (.not.ok) return
            call arguments(text,pos,actual,ok)
            if (.not.ok) return
            ok=size(formal)==size(actual)
            if (.not.ok) return
            allocate(values(size(actual)))
            do j=1,size(formal)
                if (identifier(formal(j)%text)/=len(formal(j)%text).or.len(formal(j)%text)==0) then
                    ok=.false.
                    return
                end if
                call expand(actual(j)%text,values(j),depth+1)
                if (.not.ok) return
            end do
            tokens: do while(ok)
                call next_token(def,p,a,b)
                if (b<a) exit
                do j=1,size(formal)
                    if (def(a:b)/=formal(j)%text) cycle
                    if (values(j)%used>0) call append(body,values(j)%data(:values(j)%used))
                    cycle tokens
                end do
                call append(body,def(a:b))
            end do tokens
        end subroutine
    end subroutine

    subroutine integer_literal(text,value,ok)
        character(*), intent(in) :: text
        integer(int64), intent(out) :: value
        logical, intent(inout) :: ok
        integer :: first,last,base,j,digit
        character(3) :: suffix
        value=0
        if (.not.ok) return
        ok=.false.
        first=1
        base=10
        if (index(text,'0')==1) base=8
        if (index(text,'0x')==1.or.index(text,'0X')==1) then
            first=3
            base=16
        else if (index(text,'0b')==1.or.index(text,'0B')==1) then
            first=3
            base=2
        end if
        last=verify(text,'uUlL',back=.true.)
        if (last<first.or.len(text)-last>3) return
        suffix=text(last+1:)
        do j=1,len_trim(suffix)
            suffix(j:j)=achar(ibset(iachar(suffix(j:j)),5))
        end do
        select case(suffix)
        case ('','u','l','ll','ul','lu','ull','llu')
        case default
            return
        end select
        do j=first,last
            digit=index('0123456789abcdefABCDEF',text(j:j))-1
            if (digit>15) digit=digit-6
            if (digit<0.or.digit>=base) return
            if (value>(huge(value)-digit)/base) return
            value=value*base+digit
        end do
        ok=.true.
    end subroutine

    subroutine evaluate(env, input, yes, ok)
        type(environment), intent(in) :: env
        character(*), intent(in) :: input
        logical, intent(out) :: yes, ok
        integer :: pos, a, b
        integer(int64) :: value
        type(buffer) :: expanded
        character(:), allocatable :: expr

        yes=.false.
        call expand_condition(env,input,expanded,ok)
        if (.not.ok.or.expanded%used==0) then
            ok=.false.
            return
        end if
        expr=expanded%data(:expanded%used)
        pos = 1
        ok = .true.
        call advance()
        value = parse(0, .true., 0)
        if (a <= len(expr)) ok = .false.
        yes = value /= 0
    contains
        subroutine advance()
            call next_token(expr,pos,a,b)
        end subroutine

        recursive function parse(minimum, active, depth) result(lhs)
            integer, intent(in) :: minimum, depth
            logical, intent(in) :: active
            integer(int64) :: lhs
            logical :: parens
            character(2) :: op

            lhs = 0
            if (depth > 128 .or. a > b) then
                ok = .false.
                return
            end if
            select case (expr(a:b))
            case ('(')
                call advance()
                lhs = parse(0, active, depth+1)
                if (expr(a:b) /= ')') ok = .false.
            case ('defined')
                call advance()
                parens = expr(a:b) == '('
                if (parens) call advance()
                if (identifier(expr(a:b)) == 0) ok = .false.
                if (env%lookup(expr(a:b)) > 0) lhs = 1
                if (parens) then
                    call advance()
                    if (expr(a:b) /= ')') ok = .false.
                end if
            case ('!', '-', '+', '~')
                op = expr(a:b)
                call advance()
                lhs = parse(11, active, depth+1)
                if (op == '!') lhs = merge(1,0,lhs == 0)
                if (op == '-') lhs = -lhs
                if (op == '~') lhs = not(lhs)
                ! Unary parsing already consumed its operand.
                call infix(lhs, minimum, active, depth)
                return
            case default
                ! Unexpanded identifiers (including recursion) are zero.
                if (identifier(expr(a:b))==0) call integer_literal(expr(a:b),lhs,ok)
            end select
            call advance()
            call infix(lhs, minimum, active, depth)
        end function

        recursive subroutine infix(lhs, minimum, active, depth)
            integer(int64), intent(inout) :: lhs
            integer, intent(in) :: minimum, depth
            logical, intent(in) :: active
            integer(int64) :: rhs
            integer :: rank
            logical :: needed
            character(2) :: op
            do while (ok .and. b >= a)
                select case (expr(a:b))
                case ('?')
                    if (minimum>0) return
                    call advance()
                    needed=lhs/=0
                    rhs=parse(0,active.and.needed,depth+1)
                    if (expr(a:b)/=':') ok=.false.
                    if (.not.ok) return
                    call advance()
                    lhs=parse(0,active.and..not.needed,depth+1)
                    if (needed) lhs=rhs
                    return
                case ('||')
                    rank = 1
                case ('&&')
                    rank = 2
                case ('|')
                    rank = 3
                case ('^')
                    rank = 4
                case ('&')
                    rank = 5
                case ('==','!=')
                    rank = 6
                case ('<','>','<=','>=')
                    rank = 7
                case ('<<','>>')
                    rank = 8
                case ('+','-')
                    rank = 9
                case ('*','/','%')
                    rank = 10
                case default
                    return
                end select
                if (rank < minimum) return
                op = expr(a:b)
                needed = active
                if (op == '&&' .and. lhs == 0) needed = .false.
                if (op == '||' .and. lhs /= 0) needed = .false.
                call advance()
                rhs = parse(rank+1, needed, depth+1)
                if (.not. ok) return
                if (.not. active) cycle
                select case (op)
                case ('||')
                    lhs = merge(1,0,lhs /= 0 .or. rhs /= 0)
                case ('&&')
                    lhs = merge(1,0,lhs /= 0 .and. rhs /= 0)
                case ('|')
                    lhs = ior(lhs,rhs)
                case ('^')
                    lhs = ieor(lhs,rhs)
                case ('&')
                    lhs = iand(lhs,rhs)
                case ('==')
                    lhs = merge(1,0,lhs == rhs)
                case ('!=')
                    lhs = merge(1,0,lhs /= rhs)
                case ('<')
                    lhs = merge(1,0,lhs < rhs)
                case ('>')
                    lhs = merge(1,0,lhs > rhs)
                case ('<=')
                    lhs = merge(1,0,lhs <= rhs)
                case ('>=')
                    lhs = merge(1,0,lhs >= rhs)
                case ('<<','>>')
                    ok = rhs >= 0 .and. rhs < bit_size(lhs)
                    if (ok) then
                        if (op=='<<') lhs=shiftl(lhs,rhs)
                        if (op=='>>') lhs=shifta(lhs,rhs)
                    end if
                case ('+')
                    lhs = lhs+rhs
                case ('-')
                    lhs = lhs-rhs
                case ('*')
                    lhs = lhs*rhs
                case ('/','%')
                    ok = rhs /= 0 .and. .not. (rhs == -1 .and. lhs < -huge(lhs))
                    if (.not. ok) return
                    if (op == '/') lhs = lhs/rhs
                    if (op == '%') lhs = mod(lhs,rhs)
                end select
            end do
        end subroutine
    end subroutine
end module
