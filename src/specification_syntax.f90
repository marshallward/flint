! List boundaries for IMPLICIT, DATA and EQUIVALENCE. Each iterator
! works in the original view and uses next_field's cursor convention.
module specification_syntax
    use declarations, only: span
    use semantic_views, only: semantic_source
    use token_syntax, only: next_field, closing, separator, token_word
    implicit none
    private
    public :: implicit_spec, next_implicit, data_set, next_set, data_constant, next_constant
    public :: equivalence_object, next_equivalence, next_storage_object
    public :: next_parameter
    type implicit_spec
        type(span) :: type_spec, letters
    end type
    type data_set
        type(span) :: objects, values
    end type
    type data_constant
        type(span) :: repeat, value
    end type
    type equivalence_object
        type(span) :: tokens, selectors(2)
        integer :: count = 0
    end type
contains
    ! R855 named-constant-def: share both sides of the definition with
    ! the name index and expression regions. Start at PARAMETER itself.
    logical function next_parameter(v, cursor, last, name, value) result(found)
        type(semantic_source), intent(in) :: v
        integer, intent(inout) :: cursor
        integer, intent(in) :: last
        integer, intent(out) :: name
        type(span), intent(out) :: value
        type(span) :: field
        integer :: next
        found = .false.
        next = cursor
        if (next <= 0) return
        if (token_word(v,next,last) == 'parameter' .and. token_word(v,next+1,last) == '(') then
            if (closing(v,next+1,last) /= last) return
            next = next+2
        end if
        if (.not.next_field(v,next,last-1,field)) return
        name = field%first
        if (field%last < name+2 .or. token_word(v,name+1,field%last) /= '=') return
        value = span(name+2,field%last)
        cursor = next
        found = .true.
    end function

    logical function next_implicit(v, cursor, last, spec) result(found)
        type(semantic_source), intent(in) :: v
        integer, intent(inout) :: cursor
        integer, intent(in) :: last
        type(implicit_spec), intent(out) :: spec
        type(span) :: field
        integer :: t, r, next
        found = .false.
        next = cursor
        if (.not. next_field(v, next, last, field)) return
        t = field%first+1
        if (token_word(v,field%first,field%last) == 'double') t = t+1
        if (token_word(v,t,field%last) == '*') t = t+2
        ! Only the final group contains letters: integer(kind=wp)(i-n).
        r = closing(v,t,field%last)
        if (r > 0 .and. r < field%last) t = r+1
        if (token_word(v,t,field%last) /= '(' .or. closing(v,t,field%last) /= field%last) return
        if (t+1 >= field%last) return
        spec%type_spec = span(field%first,t-1)
        spec%letters = span(t+1,field%last-1)
        cursor = next
        found = .true.
    end function

    logical function next_set(v, cursor, last, group) result(found)
        type(semantic_source), intent(in) :: v
        integer, intent(inout) :: cursor
        integer, intent(in) :: last
        type(data_set), intent(out) :: group
        integer :: left, right
        found = .false.
        if (cursor <= 0 .or. cursor > last) return
        left = separator(v,cursor,last,'/')
        if (left <= cursor .or. left >= last) return
        right = separator(v,left+1,last,'/')
        if (right <= left+1 .or. right > last) return
        group%objects = span(cursor,left-1)
        group%values = span(left+1,right-1)
        cursor = 0
        if (right < last) then
            cursor = right+1
            if (token_word(v,cursor,last) == ',') cursor = cursor+1
        end if
        found = .true.
    end function

    logical function next_constant(v, cursor, last, constant) result(found)
        type(semantic_source), intent(in) :: v
        integer, intent(inout) :: cursor
        integer, intent(in) :: last
        type(data_constant), intent(out) :: constant
        integer :: star, next
        found = .false.
        next = cursor
        if (.not. next_field(v,next,last,constant%value)) return
        associate (value => constant%value)
            star = separator(v,value%first,value%last,'*')
            if (star <= value%first .or. star == value%last) return
            if (star < value%last) then
                constant%repeat = span(value%first,star-1)
                value%first = star+1
            end if
        end associate
        cursor = next
        found = .true.
    end function

    logical function next_equivalence(v, cursor, last, group) result(found)
        type(semantic_source), intent(in) :: v
        integer, intent(inout) :: cursor
        integer, intent(in) :: last
        type(span), intent(out) :: group
        integer :: next
        found = .false.
        next = cursor
        if (.not. next_field(v,next,last,group)) return
        if (token_word(v,group%first,group%last) /= '(') return
        if (closing(v,group%first,group%last) /= group%last) return
        cursor = next
        found = .true.
    end function

    logical function next_storage_object(v, cursor, last, object) result(found)
        type(semantic_source), intent(in) :: v
        integer, intent(inout) :: cursor
        integer, intent(in) :: last
        type(equivalence_object), intent(out) :: object
        integer :: t, r, next
        found = .false.
        next = cursor
        if (.not. next_field(v,next,last,object%tokens)) return
        t = object%tokens%first
        if (v%hash(t) == 0) return
        t = t+1
        do while (t <= object%tokens%last)
            if (object%count == 2 .or. token_word(v,t,last) /= '(') return
            r = closing(v,t,object%tokens%last)
            if (r <= t+1) return
            object%count = object%count+1
            object%selectors(object%count) = span(t+1,r-1)
            t = r+1
        end do
        cursor = next
        found = .true.
    end function
end module specification_syntax
