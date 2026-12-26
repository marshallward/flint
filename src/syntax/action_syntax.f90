! Designators shared by CALL, assignment and allocation. A final group
! can be actual arguments, bounds or subscripts depending on context.
module action_syntax
    use semantic_views, only: semantic_source
    use declarations, only: span
    use token_syntax, only: token_word, closing, separator, next_field
    use flint_statements, only: stmt_allocate, stmt_deallocate, stmt_nullify
    use flint_roles, only: role_allocate, role_deallocate, role_nullify, role_source, role_mold, role_stat, role_errmsg
    implicit none
    private
    public :: call_spec, read_call, actual_arg, next_actual, allocation_list, read_allocation, allocation_item
    public :: assignment_spec, read_assignment

    type call_spec
        type(span) :: designator, arguments
        integer :: procedure_name = 0
    end type
    type actual_arg
        type(span) :: tokens, value
        logical :: alternate = .false.
    end type
    type assignment_spec
        type(span) :: lhs, rhs, bounds
        logical :: pointer = .false.
    end type
    type allocation_list
        type(span) :: type_spec
        integer :: rule = 0
        integer, private :: cursor = -1, last = 0, kind = 0
        logical, private :: options = .false., has_object = .false.
    contains
        procedure :: next
        procedure :: complete
    end type
    type allocation_item
        type(span) :: tokens, value, shape, coshape
        integer :: role = 0
    end type
contains
    ! Consume component references, keeping the last parenthesized
    ! suffix separate. Selectors on a receiver stay with that receiver.
    subroutine designator(v, first, last, t, name, suffix)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: first, last
        integer, intent(out) :: t, name
        type(span), intent(out) :: suffix
        integer :: r
        t = first
        name = 0
        do while (t <= last)
            if (v%hash(t) == 0) exit
            name = t
            t = t + 1
            do while (t <= last)
                select case (token_word(v, t, last))
                case ('(')
                    r = closing(v, t, last)
                    if (r == 0) exit
                    suffix = span(t, r)
                case ('[')
                    r = closing(v, t, last)
                    if (r == 0) exit
                    if (token_word(v, r+1, last) /= '%') return
                case default
                    exit
                end select
                t = r + 1
            end do
            if (token_word(v, t, last) /= '%') return
            suffix = span()
            t = t + 1
        end do
        t = 0
    end subroutine

    function read_call(v, start, last) result(spec)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: start, last
        type(call_spec) :: spec
        type(span) :: suffix
        integer :: t, name
        call designator(v, start+1, last, t, name, suffix)
        if (t /= last+1) return
        spec%procedure_name = name
        spec%designator = span(start+1, last)
        if (suffix%first == 0) return
        spec%designator%last = suffix%first-1
        if (last > suffix%first+1) spec%arguments = span(suffix%first+1, last-1)
    end function

    logical function next_actual(v, cursor, last, arg) result(found)
        type(semantic_source), intent(in) :: v
        integer, intent(inout) :: cursor
        integer, intent(in) :: last
        type(actual_arg), intent(out) :: arg
        integer :: t
        found = next_field(v, cursor, last, arg%tokens)
        if (.not. found) return
        t = arg%tokens%first
        if (token_word(v, t+1, arg%tokens%last) == '=') then
            if (v%hash(t) == 0) found = .false.
            t = t + 2
        end if
        arg%alternate = token_word(v, t, arg%tokens%last) == '*'
        if (arg%alternate) then
            if (t+1 /= arg%tokens%last) then
                found = .false.
            else
                associate (digits => v%text(v%lo(t+1)+1:v%hi(t+1)))
                    if (size(digits) > 5 .or. any(digits < '0' .or. digits > '9') .or. all(digits == '0')) found = .false.
                end associate
            end if
        end if
        arg%value = span(t, arg%tokens%last)
        if (t > arg%tokens%last) found = .false.
        if (.not. found) cursor = -1
    end function

    function read_assignment(v, first, last) result(spec)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: first, last
        type(assignment_spec) :: spec
        integer :: t, r
        t = first + 1
        do while (t < last)
            select case (token_word(v, t, last))
            case ('=', '=>')
                spec%pointer = token_word(v, t, last) == '=>'
                spec%lhs = span(first, t-1)
                spec%rhs = span(t+1, last)
                return
            case ('(', '[')
                r = closing(v, t, last)
                if (r == 0) return
                if (token_word(v, r+1, last) == '=>' .and. token_word(v, t, last) == '(') spec%bounds = span(t,r)
                t = r + 1
            case ('%')
                t = t + 2
            case default
                return
            end select
        end do
    end function

    function read_allocation(v, kind, start, last) result(list)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: kind, start, last
        type(allocation_list) :: list
        integer :: t
        list%kind = kind
        select case (kind)
        case (stmt_allocate)
            list%rule = 929
        case (stmt_deallocate)
            list%rule = 944
        case (stmt_nullify)
            list%rule = 942
        end select
        if (token_word(v, start+1, last) /= '(' .or. closing(v, start+1, last) /= last) return
        list%last = last-1
        if (kind == stmt_allocate) then
            t = separator(v, start+2, last-1, '::')
            if (t <= start+2) return
            if (t < last) list%type_spec = span(start+2, t-1)
        end if
        list%cursor = start+2
        if (list%type_spec%first /= 0) list%cursor = list%type_spec%last+2
    end function

    logical function complete(self)
        class(allocation_list), intent(in) :: self
        complete = self%cursor == 0 .and. self%has_object
    end function

    logical function next(self, v, item) result(found)
        class(allocation_list), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        type(allocation_item), intent(out) :: item
        integer :: first, last, cursor, t, name
        type(span) :: suffix
        found = .false.
        cursor = self%cursor
        if (.not. next_field(v, cursor, self%last, item%tokens)) return
        first = item%tokens%first
        last = item%tokens%last
        if (token_word(v, first+1, last) == '=') then
            if (self%kind == stmt_nullify .or. first+2 > last) return
            select case (token_word(v, first, last))
            case ('stat')
                item%role = role_stat
            case ('errmsg')
                item%role = role_errmsg
            case ('source', 'mold')
                if (self%kind /= stmt_allocate) return
                item%role = merge(role_source, role_mold, token_word(v, first, last) == 'source')
            case default
                return
            end select
            self%options = .true.
            item%value = span(first+2, last)
        else
            if (self%options) return
            call designator(v, first, last, t, name, suffix)
            if (t == 0) return
            item%value = item%tokens
            select case (self%kind)
            case (stmt_allocate)
                item%role = role_allocate
                if (t <= last) then
                    if (token_word(v,t,last) /= '[' .or. closing(v,t,last) /= last) return
                    item%coshape = span(t,last)
                    item%value%last = t-1
                end if
                item%shape = suffix
                if (suffix%first /= 0) item%value%last = suffix%first-1
            case default
                if (t <= last) return
                item%role = merge(role_deallocate, role_nullify, self%kind == stmt_deallocate)
            end select
            self%has_object = .true.
        end if
        self%cursor = cursor
        found = .true.
    end function
end module action_syntax
