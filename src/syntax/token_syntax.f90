! Bounded operations on inclusive semantic-token ranges.
module token_syntax
    use semantic_views, only: semantic_source
    use declarations, only: span, keyword_length, spelling, group_end
    implicit none
    private
    public :: token_word, closing, separator, next_field
contains
    function token_word(v, t, last) result(word)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: t, last
        character(keyword_length) :: word
        word = ''
        if (t > 0 .and. t <= last) word = spelling(v%text, v%lo, v%hi, t)
    end function

    integer function closing(v, t, last) result(r)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: t, last
        r = 0
        select case (token_word(v, t, last))
        case ('(', '[', '(/')
            r = group_end(v%text, v%lo, v%hi, t, last)
        end select
    end function

    ! last+1 means absent; zero means the enclosing list is unbalanced.
    integer function separator(v, first, last, key) result(t)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: first, last
        character(*), intent(in) :: key
        character(keyword_length) :: word
        t = first
        do while (t <= last)
            word = token_word(v, t, last)
            if (word == key .or. (key == ':' .and. word == '::')) return
            select case (word)
            case ('(', '[', '(/')
                t = group_end(v%text, v%lo, v%hi, t, last)
                if (t == 0) return
            case (')', ']', '/)')
                t = 0
                return
            end select
            t = t + 1
        end do
    end function

    ! Start at the first token. Zero ends the list; a nonzero cursor
    ! after iteration identifies an empty or malformed field.
    logical function next_field(v, cursor, last, field) result(found)
        type(semantic_source), intent(in) :: v
        integer, intent(inout) :: cursor
        integer, intent(in) :: last
        type(span), intent(out) :: field
        integer :: comma
        found = .false.
        if (cursor <= 0 .or. cursor > last) return
        comma = separator(v, cursor, last, ',')
        if (comma <= cursor) return
        field = span(cursor, comma-1)
        cursor = merge(comma+1, 0, comma <= last)
        found = .true.
    end function
end module token_syntax
