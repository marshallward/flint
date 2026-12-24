! Parenthesized intrinsic selectors (R706, R721, R722). Neither a
! processor kind nor a character length needs to be evaluated here.
module type_selectors
    use declarations, only: span, spelling, group_end, keyword_length
    use semantic_views, only: semantic_source
    implicit none
    private
    public :: type_selector, read_selector

    type type_selector
        type(span) :: length, kind
        logical :: complete = .false.
    end type
contains
    function read_selector(v, first, last) result(spec)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: first, last
        type(type_selector) :: spec
        integer :: i, value
        logical :: is_character, positional_length, is_kind

        if (last < first + 3) return
        if (word(first+1) /= '(' .or. word(last) /= ')') return
        is_character = word(first) == 'character'
        positional_length = .false.
        i = first + 2
        do while (i < last)
            if (word(i+1) == '=') then
                select case (word(i))
                case ('kind')
                    is_kind = .true.
                case ('len')
                    if (.not. is_character) return
                    is_kind = .false.
                case default
                    return
                end select
                i = i + 2
            else
                ! Only a positional length may precede a positional kind.
                if (i /= first + 2 .and. .not. positional_length) return
                is_kind = .not. is_character .or. positional_length
                positional_length = .not. is_kind
            end if
            if (i >= last) return
            value = i
            if (word(i) == ':' .or. word(i) == '*') then
                if (is_kind) return
                i = i + 1
                if (i < last .and. word(i) /= ',') return
            else
                do while (i < last)
                    select case (word(i))
                    case (',')
                        exit
                    case (':', '::', '=', ')', ']', '/)')
                        return
                    case ('(', '[', '(/')
                        i = group_end(v%text, v%lo, v%hi, i, last-1)
                        if (i == 0) return
                    end select
                    i = i + 1
                end do
                if (i == value) return
            end if
            if (is_kind) then
                if (spec%kind%first /= 0) return
                spec%kind = span(value, i-1)
            else
                if (spec%length%first /= 0) return
                spec%length = span(value, i-1)
            end if
            if (i == last) then
                spec%complete = .true.
                return
            end if
            if (.not. is_character) return
            i = i + 1
        end do
    contains
        function word(t) result(key)
            integer, intent(in) :: t
            character(keyword_length) :: key
            key = spelling(v%text, v%lo, v%hi, t)
        end function word
    end function read_selector
end module type_selectors
