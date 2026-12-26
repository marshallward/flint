! Structural procedure headers over an already recognized statement.
! All token numbers belong to the supplied semantic view.
module procedure_headers
    use declarations, only: span, spelling, group_end, keyword_length
    use semantic_views, only: semantic_source
    use syntax, only: statement
    use flint_statements, only: stmt_function, stmt_subroutine, stmt_entry
    implicit none
    private
    public :: header_spec, read_procedure_header, dummy_arguments, name_list, language_binding

    type header_spec
        integer :: rule=0, name=0, result_name=0, ancestor=0, parent=0
        type(span) :: prefix, arguments, binding, generic, body
        logical :: complete=.false., candidate=.false.
        type(span) :: result_type, bind_name
        logical :: elemental=.false., module_prefix=.false.
        logical :: pure_prefix=.false.,impure_prefix=.false.
    end type
contains
    ! The scope index only needs the written argument group, without
    ! requiring a complete suffix or a semantic_source.
    function dummy_arguments(text, lo, hi, opening, last) result(args)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:), hi(:), opening, last
        type(span) :: args
        integer :: finish

        if (opening < 1 .or. opening > last) return
        if (spelling(text, lo, hi, opening) /= '(') return
        finish = group_end(text, lo, hi, opening, last)
        if (finish /= 0) args = span(opening, finish)
    end function dummy_arguments

    logical function name_list(v, first, last, star) result(ok)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: first, last
        logical, intent(in) :: star
        integer :: i

        ok = first == last + 1
        if (first > last .or. mod(last-first, 2) /= 0) return
        do i = first, last, 2
            if (v%hash(i) == 0) then
                if (.not. star .or. spelling(v%text, v%lo, v%hi, i) /= '*') return
            end if
            if (i > first) then
                if (spelling(v%text, v%lo, v%hi, i-1) /= ',') return
            end if
        end do
        ok = .true.
    end function name_list

    ! R808 and R1531. The caller has already matched the outer group.
    logical function language_binding(v, first, last, name) result(ok)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: first, last
        type(span), optional, intent(out) :: name

        ok = .false.
        if (last < first + 3) return
        if (spelling(v%text, v%lo, v%hi, first+1) /= '(') return
        if (spelling(v%text, v%lo, v%hi, first+2) /= 'c') return
        if (last /= first + 3) then
            if (last < first + 7) return
            if (spelling(v%text, v%lo, v%hi, first+3) /= ',') return
            if (spelling(v%text, v%lo, v%hi, first+4) /= 'name') return
            if (spelling(v%text, v%lo, v%hi, first+5) /= '=') return
            if (present(name)) name = span(first+6, last-1)
        end if
        ok = .true.
    end function language_binding

    subroutine read_procedure_header(v, item, s, h)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: item
        integer, intent(in) :: s
        type(header_spec), intent(out) :: h
        integer :: first, last, t, r
        type(span) :: args
        logical :: template

        first = item%code
        last = v%stmt(s+1)
        h%name = item%name
        select case (item%kind)
        case (stmt_function)
            h%rule = 1533
        case (stmt_subroutine)
            h%rule = 1538
        case (stmt_entry)
            h%rule = 1544
            h%name = first + 1
        case default
            return
        end select
        if (h%name <= first .or. h%name > last) return
        if (v%hash(h%name) == 0) return
        template = word(first) == 'template'
        if (h%name > first + 1) then
            h%prefix = span(first, h%name-2)
            call read_prefix()
        end if

        t = h%name + 1
        ! Preserve the result of an LFortran template while leaving its
        ! nonstandard parameter list opaque and the header incomplete.
        if (template .and. word(t) == '{') then
            do while (t <= last)
                if (word(t) == '}') exit
                t = t + 1
            end do
            if (t > last) return
            t = t + 1
        end if
        if (word(t) == '(') then
            args = dummy_arguments(v%text, v%lo, v%hi, t, last)
            if (args%first == 0) return
            if (.not. name_list(v, args%first+1, args%last-1, item%kind /= stmt_function)) return
            h%arguments = args
            t = args%last + 1
        else if (item%kind == stmt_function) then
            return
        end if

        ! R1535 admits RESULT and BIND in either order.
        do while (t <= last)
            if (word(t+1) /= '(') return
            r = group_end(v%text, v%lo, v%hi, t+1, last)
            if (r == 0) return
            select case (word(t))
            case ('result')
                if (item%kind == stmt_subroutine .or. h%result_name /= 0 .or. r /= t + 3) return
                if (v%hash(t+2) == 0) return
                h%result_name = t + 2
            case ('bind')
                if (h%binding%first /= 0) return
                if (.not. language_binding(v, t, r, h%bind_name)) return
                h%binding = span(t, r)
            case default
                return
            end select
            t = r + 1
        end do
        h%complete = .not. template
    contains
        function word(i) result(key)
            integer, intent(in) :: i
            character(keyword_length) :: key
            key = ''
            if (i >= first .and. i <= last) key = spelling(v%text, v%lo, v%hi, i)
        end function word

        ! R1530 permits a single declaration-type-spec among single-word
        ! modifiers. Peel modifiers from both ends so selector contents
        ! (including names such as ELEMENTAL) remain opaque.
        subroutine read_prefix()
            integer :: a, b
            a = h%prefix%first
            b = h%prefix%last
            if (template) a = a + 1
            do while (a <= b)
                if (.not. modifier(a)) exit
                a = a + 1
            end do
            do while (a <= b)
                if (.not. modifier(b)) exit
                b = b - 1
            end do
            if (a <= b .and. item%kind == stmt_function) h%result_type = span(a, b)
        end subroutine read_prefix

        logical function modifier(i)
            integer, intent(in) :: i
            modifier = .true.
            select case (word(i))
            case ('elemental')
                h%elemental = .true.
            case ('module')
                h%module_prefix = .true.
            case ('pure','simple')
                h%pure_prefix=.true.
            case ('impure')
                h%impure_prefix=.true.
            case ('non_recursive','recursive')
            case default
                modifier = .false.
            end select
        end function modifier
    end subroutine read_procedure_header
end module procedure_headers
