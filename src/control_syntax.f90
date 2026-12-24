! Statement headers independent of construct matching and expression parsing.
module control_syntax
    use semantic_views, only: semantic_source
    use declarations, only: span
    use token_syntax, only: token_word, closing, separator, next_field
    use flint_statements, only: stmt_associate, stmt_select, stmt_branch, stmt_guard, stmt_if, stmt_if_stmt, &
        stmt_where, stmt_where_stmt, stmt_arithmetic_if
    implicit none
    private
    public :: control_header, read_control, selector_spec, next_selector, loop_control, read_loop
    public :: stop_spec, read_stop, goto_spec, read_goto
    public :: implied_do_spec, read_implied_do
    type implied_do_spec
        type(span) :: tokens, integer_spec, objects
        integer :: variable = 0, parent = 0
    end type
    type control_header
        integer :: rule = 0, end_name = 0
        type(span) :: contents
        logical :: complete = .false.
    end type
    type selector_spec
        integer :: name = 0
        type(span) :: value
    end type
    type loop_control
        integer :: label = 0, variable = 0, concurrent = 0
        type(span) :: condition, limits
        logical :: complete = .false.
    end type
    type stop_spec
        type(span) :: code, quiet
        logical :: complete = .false.
    end type
    type goto_spec
        type(span) :: labels, index
        integer :: variable = 0
        logical :: complete = .false.
    end type
contains
    ! A top-level equals distinguishes a loop from a parenthesized
    ! expression. Keyword arguments inside a nested call do not count.
    subroutine read_implied_do(v, field, data, loop, complete)
        type(semantic_source), intent(in) :: v
        type(span), intent(in) :: field
        logical, intent(in) :: data
        type(implied_do_spec), intent(out) :: loop
        logical, intent(out) :: complete
        integer :: a, b, eq, comma, t, n
        type(span) :: limit
        a = field%first
        b = field%last
        complete = .true.
        if (token_word(v,a,b) /= '(') return
        if (closing(v,a,b) /= b) return
        eq = separator(v,a+1,b-1,'=')
        if (eq == b) return
        complete = .false.
        if (eq < a+4 .or. eq >= b-1) return
        comma = a
        do
            t = separator(v,comma+1,eq-1,',')
            if (t == 0) return
            if (t >= eq) exit
            comma = t
        end do
        if (comma <= a+1 .or. v%hash(eq-1) == 0) return
        if (comma /= eq-2) then
            if (.not. data .or. token_word(v,comma+1,b) /= 'integer' .or. token_word(v,eq-2,b) /= '::') return
            if (comma+4 /= eq .and. closing(v,comma+2,b) /= eq-3) return
            loop%integer_spec = span(comma+1,eq-3)
        end if
        loop%tokens = field
        loop%objects = span(a+1,comma-1)
        loop%variable = eq-1
        t = eq+1
        n = 0
        do while (next_field(v,t,b-1,limit))
            n = n+1
        end do
        complete = t == 0 .and. n >= 2 .and. n <= 3
    end subroutine

    function read_control(v, kind, start, last) result(h)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: kind, start, last
        type(control_header) :: h
        integer :: t, r
        logical :: grouped
        t = start+1
        grouped = .true.
        select case (kind)
        case (stmt_associate)
            h%rule = 1103
        case (stmt_select)
            if (token_word(v,start,last) == 'select') t = t+1
            select case (token_word(v,t-1,last))
            case ('case','selectcase')
                h%rule = 1143
            case ('rank','selectrank')
                h%rule = 1151
            case ('type','selecttype')
                h%rule = 1155
            case default
                return
            end select
        case (stmt_if, stmt_if_stmt, stmt_arithmetic_if)
            h%rule = merge(1137,1141,kind == stmt_if)
            if (kind == stmt_arithmetic_if) h%rule = 0
        case (stmt_where, stmt_where_stmt)
            h%rule = merge(1044,1042,kind == stmt_where)
        case (stmt_branch)
            if (token_word(v,start,last) == 'else') then
                select case (token_word(v,t,last))
                case ('if','where')
                    t = t+1
                end select
            end if
            grouped = token_word(v,t,last) == '('
            select case (token_word(v,t-1,last))
            case ('where','elsewhere')
                h%rule = merge(1048,1049,grouped)
            case ('if','elseif')
                h%rule = 1138
                if (.not. grouped) return
            case default
                h%rule = 1139
            end select
        case (stmt_guard)
            select case (token_word(v,start,last))
            case ('case')
                h%rule = 1144
            case ('rank')
                h%rule = 1152
            case ('type','class')
                h%rule = 1156
                if (token_word(v,t,last) == 'is') t = t+1
            end select
            if (token_word(v,t,last) == 'default') then
                grouped = .false.
                t = t+1
            end if
        case default
            return
        end select
        if (grouped) then
            if (token_word(v,t,last) /= '(') return
            r = closing(v,t,last)
            if (r <= t+1) return
            h%contents = span(t+1,r-1)
            t = r+1
        end if
        if (h%rule == 1137 .or. h%rule == 1138) then
            if (token_word(v,t,last) /= 'then') return
            t = t+1
        end if
        select case (kind)
        case (stmt_guard, stmt_branch)
            if (t <= last) then
                if (t /= last .or. v%hash(t) == 0) return
                h%end_name = t
            end if
            h%complete = .true.
        case (stmt_if_stmt, stmt_where_stmt, stmt_arithmetic_if)
            h%complete = t <= last
        case default
            h%complete = t == last+1
        end select
    end function

    logical function next_selector(v, cursor, last, selector) result(found)
        type(semantic_source), intent(in) :: v
        integer, intent(inout) :: cursor
        integer, intent(in) :: last
        type(selector_spec), intent(out) :: selector
        integer :: t
        found = next_field(v,cursor,last,selector%value)
        if (.not. found) return
        t = selector%value%first
        if (token_word(v,t+1,selector%value%last) == '=>') then
            if (v%hash(t) == 0 .or. t+2 > selector%value%last) then
                cursor = -1
                found = .false.
                return
            end if
            selector%name = t
            selector%value%first = t+2
        end if
    end function

    function read_loop(v, start, last) result(loop)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: start, last
        type(loop_control) :: loop
        integer :: t
        t = start+1
        if (t <= last) then
            associate (label => v%text(v%lo(t)+1:v%hi(t)))
                if (all(label >= '0' .and. label <= '9')) then
                    loop%label = t
                    t = t+1
                end if
            end associate
        end if
        if (token_word(v,t,last) == ',') t = t+1
        if (t > last) then
            loop%complete = token_word(v,last,last) /= ','
        else if (token_word(v,t+1,last) == '=') then
            loop%variable = t
            loop%limits = span(t+2,last)
            loop%complete = v%hash(t) /= 0 .and. t+2 <= last
        else if (token_word(v,t,last) == 'while') then
            if (token_word(v,t+1,last) /= '(' .or. closing(v,t+1,last) /= last) return
            loop%condition = span(t+2,last-1)
            loop%complete = t+2 < last
        else if (token_word(v,t,last) == 'concurrent') then
            if (token_word(v,t+1,last) /= '(') return
            loop%concurrent = t+1
            loop%complete = .true.
        end if
    end function

    function read_stop(v, start, last) result(spec)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: start, last
        type(stop_spec) :: spec
        integer :: first, comma
        first = start+1
        if (token_word(v,start,last) == 'error') first = first+1
        comma = separator(v,first,last,',')
        if (comma == 0) return
        if (comma > first) spec%code = span(first,comma-1)
        if (comma <= last) then
            if (comma+3 > last) return
            if (token_word(v,comma+1,last) /= 'quiet' .or. token_word(v,comma+2,last) /= '=') return
            spec%quiet = span(comma+3,last)
        end if
        spec%complete = .true.
    end function

    function read_goto(v, start, last) result(spec)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: start, last
        type(goto_spec) :: spec
        integer :: t, r
        t = start+1
        if (token_word(v,start,last) == 'go' .and. token_word(v,t,last) == 'to') t = t+1
        if (t > last) return
        if (token_word(v,t,last) == '(') then
            r = closing(v,t,last)
            if (r <= t+1) return
            spec%labels = span(t+1,r-1)
            t = r+1
            if (token_word(v,t,last) == ',') t = t+1
            if (t > last) return
            spec%index = span(t,last)
        else if (v%hash(t) /= 0) then
            spec%variable = t
            t = t+1
            if (t <= last) then
                if (token_word(v,t,last) == ',') t = t+1
                if (token_word(v,t,last) /= '(' .or. closing(v,t,last) /= last) return
                spec%labels = span(t+1,last-1)
            end if
        else
            spec%labels = span(t,last)
            if (t /= last) return
        end if
        spec%complete = .true.
    end function
end module control_syntax
