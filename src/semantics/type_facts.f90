! Node-indexed results shared by binding, inference and access analysis.
module type_facts
    use array_characteristics, only: array_info,unknown_bound
    use flint_processor, only: processor_model, decimal_kind
    use declared_types, only: whole, floating, cmplx_type, boolean, string_type
    use iso_fortran_env, only: int8, int16
    use intrinsic_modules, only: parameter_name
    use declared_types, only: unknown,type_specification
    use declarations, only: span
    use binding_maps, only: unbound
    use semantic_views, only: semantic_source
    use bulk_scanner, only: fold_span
    implicit none
    private
    public :: type_fact, reference_binding, same_kind, selector
    integer(int8), parameter, public :: kind_unknown=0, kind_default=1, kind_double=2, kind_explicit=3
    integer(int8), parameter, public :: arguments_unchecked=0, arguments_valid=1, arguments_invalid=2, arguments_unknown=3
    character(9), parameter, public :: argument_status_label(0:3) = [character(9) :: 'unchecked','valid','invalid','unknown']
    ! A target is either an opening statement in this view or a unit
    ! in this link. Neither is the result variable's declaration.
    type reference_binding
        integer :: kind=unbound, local_function=0, project_function=0
        ! A positive slot with no source owner identifies a module parameter.
        integer :: declaration_token=0, object_owner=0, object_slot=0
        integer :: project_subroutine=0, local_subroutine=0
        ! Call-site evidence never propagates through a result expression.
        integer(int8) :: argument_status=arguments_unchecked, argument_reason=0
        integer(int16) :: attributes=0
        ! Borrowed from a local declaration. Read extents only when a
        ! relation between actual arguments needs more than their ranks.
        type(span) :: declared_shape
        type(span) :: upper_vector,lower_vector
        logical :: use_associated=.false.
    contains
        procedure :: module_parameter
    end type
    type type_fact
        integer :: category=unknown, rank=-1
        integer :: definition=0, type_name=0
        integer :: index_token=0, associate_token=0
        ! Symbolic selectors are source spellings, not target kind numbers.
        character(63) :: kind=''
        ! DEFAULT and DOUBLE are legal identifiers too. Keep the origin
        ! of the spelling in the byte beside the 63-character selector.
        integer(int8) :: kind_form=kind_unknown
        integer(int16) :: storage_bytes=0
        ! Never dereference a project identity as a local statement/token.
        integer :: project_definition=0, kind_owner=0, kind_value=0
        ! Positive selector returned by KIND or SELECTED_*_KIND. Distinct
        ! from the kind of the default integer containing that value.
        integer :: inquiry_value=0
        ! Number of characters per element. Zero is a known empty string.
        integer :: char_length=-1
        integer :: extent(15)=-1,lower(15)=unknown_bound
        integer :: integer_value=unknown_bound,corank=-1
        ! A local scalar declaration token plus a known displacement.
        integer :: relative_to=0,displacement=0
        logical :: shape_conflict=.false.,invalid_section=.false.
    contains
        procedure :: set_kind
        procedure :: set_bounds
        procedure :: set_specification
        procedure :: set_selector
        procedure :: copy_kind
        procedure :: resolve_kind
    end type
contains
    function module_parameter(self) result(name)
        class(reference_binding), intent(in) :: self
        character(48) :: name
        name=''
        if (self%object_owner==0) name=parameter_name(self%object_slot)
    end function

    ! Copy the written type independently of rank and scope. A single
    ! selector token has a spelling here; its owner and processor value
    ! are supplied by the caller. Longer selectors require a kind query.
    subroutine set_specification(self,v,spec)
        class(type_fact), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        type(type_specification), intent(in) :: spec
        integer :: t
        self%category=spec%category
        self%char_length=spec%char_length
        self%type_name=spec%type_name
        t=spec%selector%first
        if (spec%double_precision) then
            call self%set_kind(kind_double)
        else if (spec%default_kind) then
            call self%set_kind(kind_default)
        else if (t/=0.and.t==spec%selector%last) then
            call self%set_selector(selector(v,v%lo(t),v%hi(t)),0)
        else
            call self%set_kind(kind_unknown)
            self%storage_bytes=spec%storage_bytes
        end if
    end subroutine

    ! Rank is also available on summaries that omit the optional bounds
    ! record. A vector's first element is never a scalar expression value.
    pure subroutine set_bounds(self,rank,bounds)
        class(type_fact), intent(inout) :: self
        integer, intent(in) :: rank
        type(array_info), intent(in) :: bounds
        self%rank=rank
        self%corank=bounds%corank
        self%lower=bounds%lower
        self%extent=bounds%extent
        self%integer_value=unknown_bound
        if (rank==0.and.bounds%count==0) self%integer_value=bounds%value(1)
    end subroutine

    pure subroutine set_kind(self, form)
        class(type_fact), intent(inout) :: self
        integer(int8), intent(in) :: form
        self%kind_owner = 0
        self%kind_value = 0
        self%kind_form = form
        self%storage_bytes=0
        select case(form)
        case (kind_default)
            self%kind = 'default'
        case (kind_double)
            self%kind = 'double'
        case default
            self%kind = ''
            self%kind_form = kind_unknown
        end select
    end subroutine

    pure subroutine set_selector(self, key, owner)
        class(type_fact), intent(inout) :: self
        character(*), intent(in) :: key
        integer, intent(in) :: owner
        if (key == '' .or. len_trim(key) > len(self%kind)) then
            call self%set_kind(kind_unknown)
            return
        end if
        self%kind_form = kind_explicit
        self%storage_bytes=0
        self%kind = key
        self%kind_owner = owner
        self%kind_value = 0
    end subroutine

    pure subroutine copy_kind(self, other)
        class(type_fact), intent(inout) :: self
        type(type_fact), intent(in) :: other
        self%kind_form = other%kind_form
        self%storage_bytes=other%storage_bytes
        self%kind = other%kind
        self%kind_owner = other%kind_owner
        self%kind_value = other%kind_value
    end subroutine

    subroutine resolve_kind(self,model)
        class(type_fact), intent(inout) :: self
        type(processor_model), intent(in) :: model
        integer :: width
        ! GNU star sizes count bytes for the whole entity. COMPLEX*16
        ! uses two eight-byte components; REAL*16 uses a single one.
        if (self%storage_bytes>0.and.model%gnu_order) then
            width=self%storage_bytes
            select case(self%category)
            case(whole,boolean)
                if (any(width==[1,2,4,8,16])) self%kind_value=width
            case(floating,cmplx_type)
                if (self%category==cmplx_type) then
                    if (mod(width,2)/=0) return
                    width=width/2
                end if
                if (any(width==[4,8,10,16])) self%kind_value=width
            end select
            return
        end if
        select case(self%kind_form)
        case(kind_default)
            select case(self%category)
            case(whole)
                self%kind_value=model%integer_kind
            case(floating,cmplx_type)
                self%kind_value=model%real_kind
            case(boolean)
                self%kind_value=model%logical_kind
            case(string_type)
                self%kind_value=model%character_kind
            end select
        case(kind_double)
            self%kind_value=model%double_kind
        case(kind_explicit)
            if (self%kind_value==0) self%kind_value=decimal_kind(self%kind)
        end select
    end subroutine

    pure logical function same_kind(a,b)
        type(type_fact), intent(in) :: a,b
        same_kind=a%kind_form==b%kind_form.and.a%kind==b%kind.and.a%kind_owner==b%kind_owner
        if (a%kind_value==0.and.b%kind_value==0) return
        if (a%category==b%category.or.(a%category==floating.and.b%category==cmplx_type).or. &
           (a%category==cmplx_type.and.b%category==floating)) then
            if (a%kind_form==kind_unknown.or.b%kind_form==kind_unknown.or. &
                (a%kind_value>0.and.b%kind_value>0)) same_kind=a%kind_value==b%kind_value
        end if
    end function

    function selector(v,a,b) result(key)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: a,b
        character(63) :: key
        key=''
        if (b>a.and.b-a<=len(key)) call fold_span(v%text,a,b,key)
    end function
end module
