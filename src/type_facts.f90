! Semantic facts shared by expression and intrinsic result inference.
module type_facts
    use symbols, only: unknown
    use expansion, only: semantic_source
    use bulk_scanner, only: fold_span
    implicit none
    private
    public :: type_fact, same_kind, selector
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
