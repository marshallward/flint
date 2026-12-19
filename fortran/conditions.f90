! Integer condition evaluator for source selection, not Fortran token expansion.
module conditions
    use iso_fortran_env, only: int64
    implicit none
    private
    public :: environment, identifier, evaluate, whitespace
    character(*), parameter :: whitespace = ' ' // achar(9) // achar(13)
    character(*), parameter :: letters = 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz_'
    character(*), parameter :: digits = '0123456789'

    type macro
        character(:), allocatable :: name, replacement
        integer(int64) :: value
    end type
    type environment
        type(macro), allocatable :: items(:)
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
        do i = env%used, 1, -1
            if (env%items(i)%name == name) return
        end do
        i = 0
    end function

    subroutine undefine(env, name)
        class(environment), intent(inout) :: env
        character(*), intent(in) :: name
        integer :: i
        i = env%lookup(name)
        if (i == 0) return
        if (i /= env%used) env%items(i) = env%items(env%used)
        env%used = env%used-1
    end subroutine

    subroutine define(env, name, replacement)
        class(environment), intent(inout) :: env
        character(*), intent(in) :: name, replacement
        type(macro), allocatable :: larger(:)
        integer :: i, j, status
        i = env%lookup(name)
        if (i == 0) then
            if (.not. allocated(env%items)) allocate(env%items(32))
            if (env%used == size(env%items)) then
                allocate(larger(2*env%used))
                larger(:env%used) = env%items
                call move_alloc(larger, env%items)
            end if
            env%used = env%used+1
            i = env%used
            env%items(i)%name = name
        end if
        ! Match Flint's integer treatment of nonnumeric and function macros.
        env%items(i)%value = 1
        env%items(i)%replacement = trim(adjustl(replacement))
        j = verify(replacement, whitespace)
        if (j == 0) return
        if (j == 1 .and. replacement(j:j) == '(') then
            env%items(i)%value = 0
        else if (verify(trim(replacement(j:)), digits) == 0) then
            read(replacement(j:), *, iostat=status) env%items(i)%value
            if (status /= 0) env%items(i)%value = 1
        end if
    end subroutine

    subroutine evaluate(env, expr, yes, ok)
        type(environment), intent(in) :: env
        character(*), intent(in) :: expr
        logical, intent(out) :: yes, ok
        integer :: pos, a, b
        integer(int64) :: value

        pos = 1
        ok = .true.
        call advance()
        value = parse(1, .true., 0)
        if (a <= len(expr)) ok = .false.
        yes = value /= 0
    contains
        subroutine advance()
            integer :: n
            do while (pos <= len(expr))
                if (index(whitespace,expr(pos:pos)) == 0) exit
                pos = pos+1
            end do
            a = pos
            b = a-1
            if (a > len(expr)) return
            n = identifier(expr(a:))
            if (index(digits,expr(a:a)) > 0) then
                n = verify(expr(a:),digits)-1
                if (n == -1) n = len(expr)-a+1
            else if (a < len(expr)) then
                select case (expr(a:a+1))
                case ('&&','||','==','!=','>=','<=','<<','>>')
                    n = 2
                end select
            end if
            b = a+max(n,1)-1
            pos = b+1
        end subroutine

        recursive function parse(minimum, active, depth) result(lhs)
            integer, intent(in) :: minimum, depth
            logical, intent(in) :: active
            integer(int64) :: lhs
            integer :: i, status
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
                lhs = parse(1, active, depth+1)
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
                if (identifier(expr(a:b)) > 0) then
                    i = env%lookup(expr(a:b))
                    if (i > 0) lhs = env%items(i)%value
                else if (verify(expr(a:b),digits) == 0) then
                    read(expr(a:b),*,iostat=status) lhs
                    if (status /= 0) ok = .false.
                else
                    ok = .false.
                end if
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
                    if (ok) lhs = ishft(lhs,merge(rhs,-rhs,op == '<<'))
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
