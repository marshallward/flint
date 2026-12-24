! Object lists in standalone ALLOCATABLE, CODIMENSION, DIMENSION,
! POINTER, TARGET and COMMON statements. Bounds stay in their original view.
module attribute_objects
    use declarations, only: span, spelling, group_end
    use semantic_views, only: semantic_source
    use syntax, only: statement
    use flint_statements, only: stmt_allocatable, stmt_codimension, stmt_dimension, stmt_pointer, stmt_target, stmt_common
    use token_syntax, only: token_word
    implicit none
    private
    public :: attribute_object, object_list, read_objects

    type attribute_object
        integer :: name = 0
        type(span) :: shape, coshape, block_prefix
    end type

    type object_list
        integer :: rule = 0, object_rule = 0
        integer, private :: cursor = 0, last = 0, kind = 0
    contains
        procedure :: next
        procedure :: complete
    end type
contains
    function read_objects(v, item, s) result(list)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: item
        integer, intent(in) :: s
        type(object_list) :: list

        list%kind = item%kind
        select case (item%kind)
        case (stmt_allocatable)
            list%rule = 832
            list%object_rule = 833
        case (stmt_codimension)
            list%rule = 837
            list%object_rule = 838
        case (stmt_dimension)
            list%rule = 851
        case (stmt_common)
            list%rule = 876
            list%object_rule = 877
        case (stmt_pointer)
            list%rule = 856
            list%object_rule = 857
        case (stmt_target)
            list%rule = 862
            list%object_rule = 863
        case default
            return
        end select
        list%cursor = item%code + 1
        list%last = v%stmt(s+1)
        if (list%cursor > list%last .or. item%kind == stmt_common) return
        if (spelling(v%text, v%lo, v%hi, list%cursor) == '::') list%cursor = list%cursor + 1
    end function read_objects

    logical function complete(self)
        class(object_list), intent(in) :: self
        complete = self%rule /= 0 .and. self%cursor == 0
    end function complete

    ! Advance only after a complete object, so a malformed suffix cannot
    ! turn a name inside a bound into the next object.
    logical function next(self, v, object) result(found)
        class(object_list), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        type(attribute_object), intent(out) :: object
        integer :: t, last, finish

        found = .false.
        t = self%cursor
        last = self%last
        if (t <= 0 .or. t > last) return
        if (self%kind == stmt_common) then
            select case (token_word(v,t,last))
            case ('//')
                object%block_prefix = span(t,t)
                t = t+1
            case ('/')
                finish = t+1
                if (finish > last) return
                if (v%hash(finish) /= 0) finish = finish+1
                if (token_word(v,finish,last) /= '/') return
                object%block_prefix = span(t,finish)
                t = finish+1
            end select
            if (t > last) return
        end if
        if (v%hash(t) == 0) return
        object%name = t
        t = t + 1
        if (t <= last) then
            if (spelling(v%text, v%lo, v%hi, t) == '(') then
                if (self%kind == stmt_codimension) return
                finish = group_end(v%text, v%lo, v%hi, t, last)
                if (finish <= t + 1) return
                object%shape = span(t, finish)
                t = finish + 1
            end if
        end if
        if (self%kind == stmt_dimension .and. object%shape%first == 0) return
        if (t <= last) then
            if (spelling(v%text, v%lo, v%hi, t) == '[') then
                if (self%kind == stmt_dimension .or. self%kind == stmt_pointer .or. self%kind == stmt_common) return
                finish = group_end(v%text, v%lo, v%hi, t, last)
                if (finish <= t + 1) return
                object%coshape = span(t, finish)
                t = finish + 1
            end if
        end if
        if (self%kind == stmt_codimension .and. object%coshape%first == 0) return
        if (t <= last) then
            select case (token_word(v,t,last))
            case (',')
                self%cursor = t+1
            case ('/', '//')
                if (self%kind /= stmt_common) return
                self%cursor = t
            case default
                return
            end select
        else
            self%cursor = 0
        end if
        found = .true.
    end function next
end module attribute_objects
