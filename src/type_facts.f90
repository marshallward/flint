! Node-indexed results shared by binding, inference and access analysis.
module type_facts
    use intrinsic_modules, only: parameter_name
    use declared_types, only: unknown
    use binding_maps, only: unbound
    use semantic_views, only: semantic_source
    use bulk_scanner, only: fold_span
    implicit none
    private
    public :: type_fact, reference_binding, same_kind, selector
    ! A target is either an opening statement in this view or a unit
    ! in this link. Neither is the result variable's declaration.
    type reference_binding
        integer :: kind=unbound, local_function=0, project_function=0
        ! A positive slot with no source owner identifies a module parameter.
        integer :: declaration_token=0, object_owner=0, object_slot=0
        integer :: project_subroutine=0
    contains
        procedure :: module_parameter
    end type
    type type_fact
        integer :: category=unknown, rank=-1
        integer :: definition=0, type_name=0
        integer :: index_token=0, associate_token=0
        ! Symbolic selectors are source spellings, not target kind numbers.
        character(63) :: kind=''
        ! Never dereference a project identity as a local statement/token.
        integer :: project_definition=0, kind_owner=0
    end type
contains
    function module_parameter(self) result(name)
        class(reference_binding), intent(in) :: self
        character(48) :: name
        name=''
        if (self%object_owner==0) name=parameter_name(self%object_slot)
    end function

    logical function same_kind(a,b)
        type(type_fact), intent(in) :: a,b
        same_kind=a%kind==b%kind.and.a%kind_owner==b%kind_owner
    end function

    function selector(v,a,b) result(key)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: a,b
        character(63) :: key
        key=''
        if (b>a.and.b-a<=len(key)) call fold_span(v%text,a,b,key)
    end function
end module
