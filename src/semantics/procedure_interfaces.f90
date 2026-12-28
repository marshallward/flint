! A summary owns its spellings. No token from the provider is interpreted
! in the caller's view. Only typed indexes need this information.
module procedure_interfaces
    use iso_fortran_env, only: int16
    use array_characteristics, only: unknown_bound
    use integer_values, only: integer_instruction,integer_stack
    use expressions, only: name_node
    use kind_queries, only: kind_query
    use semantic_views, only: semantic_source
    use syntax, only: statement
    use declared_types, only: declaration_lookup,intent_unspecified
    use type_facts, only: type_fact
    implicit none
    private
    public :: procedure_interface, dummy_characteristics, read_interface
    type dummy_characteristics
        type(type_fact) :: declared
        type(kind_query), allocatable :: query
        integer(int16) :: attributes=0
        integer :: intent=intent_unspecified
        integer :: elements=-1, extent_dummy=0
        logical :: assumed_shape=.false., contiguous=.false., value=.false., parameterized=.false.
    end type
    type procedure_interface
        integer :: opening=0
        logical :: elemental=.false., pure_procedure=.false.
        character(63), allocatable :: names(:)
        type(dummy_characteristics), allocatable :: dummy(:)
        type(integer_instruction), allocatable :: formula(:)
    contains
        procedure :: integer_result
    end type
    interface
        module subroutine read_interface(v,st,s,sig,names)
            type(semantic_source), intent(in) :: v
            type(statement), intent(in) :: st(0:)
            integer, intent(in) :: s
            type(procedure_interface), intent(out) :: sig
            class(declaration_lookup), intent(in) :: names
        end subroutine
    end interface
contains
    integer function integer_result(self,values) result(x)
        class(procedure_interface), intent(in) :: self
        integer, intent(in) :: values(:)
        type(integer_stack) :: stack
        integer :: i,value
        x=unknown_bound
        if (.not.allocated(self%formula)) return
        if (size(values)/=size(self%dummy).or.any(values==unknown_bound)) return
        do i=1,size(self%formula)
            associate(term=>self%formula(i))
                value=term%value
                if (term%op==name_node) value=values(term%value)
                if (.not.stack%apply(term%op,value)) return
            end associate
        end do
        x=stack%result()
    end function
end module
