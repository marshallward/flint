! Data crossing the summary/link boundary and the selected-view lookup
! contract. Neither side needs to import the other's implementation.
module bound_expressions
    use array_characteristics, only: array_info
    use integer_values, only: integer_instruction
    use semantic_views, only: semantic_source
    implicit none
    private
    ! Only unresolved module expressions need owned storage. In postfix
    ! order operands precede their operator; no selected-view tokens remain.
    type, extends(integer_instruction), public :: bound_term
        character(63) :: name=''
    end type
    ! Axis zero is the scalar initializer, -i and i are lower and
    ! upper bounds, and 15+i is element i of a vector initializer.
    type, public :: pending_bound
        integer :: axis=0
        type(bound_term), allocatable :: terms(:)
    end type
    type, public :: pending_bounds
        logical :: single=.false.
        type(pending_bound), allocatable :: list(:)
    end type
    type, abstract, public :: bound_provider
    contains
        procedure(get_parameter), deferred :: bound_parameter
        procedure(visible_function), deferred :: allows_intrinsic
        procedure(spec_value), deferred :: specification_value
    end type
    abstract interface
        integer function spec_value(self,v,scope,t,values)
            import bound_provider,semantic_source
            class(bound_provider), intent(inout) :: self
            type(semantic_source), intent(in) :: v
            integer, intent(in) :: scope,t,values(:)
        end function
        logical function visible_function(self,v,scope,name)
            import bound_provider,semantic_source
            class(bound_provider), intent(inout) :: self
            type(semantic_source), intent(in) :: v
            integer, intent(in) :: scope
            character(*), intent(in) :: name
        end function
        subroutine get_parameter(self,v,scope,t,result)
            import bound_provider,semantic_source,array_info
            class(bound_provider), intent(inout) :: self
            type(semantic_source), intent(in) :: v
            integer, intent(in) :: scope,t
            type(array_info), intent(out) :: result
        end subroutine
    end interface
end module
