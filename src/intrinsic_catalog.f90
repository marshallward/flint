! A spelling is a candidate. Its visibility still depends on the scope.
! Catalog indices are internal; zero means no candidate.
module intrinsic_catalog
    implicit none
    private
    public :: intrinsic_id, intrinsic_name, procedures, modeled_count, intrinsic_entry
    public :: argument_form, forms, max_dummies, module_function, elemental_function
    integer, parameter, public :: generic_function=1, generic_subroutine=2, specific_function=3, &
        environment_procedure=4, c_procedure=5, other_callable=6, ieee_procedure=7
    integer, parameter, public :: no_rule=0, logical_inquiry=1, absolute_value=2, real_complex_result=3, &
        to_real=4, to_integer=5, logical_reduction=6, trim_string=7, array_size=8, bound_result=9, &
        integer_inquiry=10, image_number=11, extremum=12, contextual=13, array_shape=14, &
        count_reduction=15, numeric_reduction=16, ordered_reduction=17, real_result=18, &
        imaginary_part=19, complex_result=20, arithmetic_pair=21, real_pair=22, double_pair=23, angle_result=24, &
        round_real=25, round_integer=26, to_double=27, to_complex=28, to_logical=29, &
        huge_result=30, reshape_result=31, ieee_predicate=32, adjust_string=33, repeat_string=34, &
        length_result=35, character_integer=36, search_result=37, character_result=38, lexical_result=39, &
        cobound_result=40

    ! Fixed signatures use bounded stack storage. Variadic arguments stay
    ! in tree order and never index a buffer by a user-supplied suffix.
    integer, parameter :: max_dummies=8
    integer, parameter, public :: fixed_slots=0, reduction_slots=1, complex_slots=2
    character(16), parameter :: empty(max_dummies)=''
    type argument_form
        integer :: required=0
        character(16) :: dummy(max_dummies)=''
        integer :: alternate_slot=0
        character(16) :: alternate=''
        logical :: variadic=.false.
        integer :: unary_form=0, positional=fixed_slots
    end type
    ! Store each form once, including when two result rules share it.
    integer, parameter :: a_form=1, x_form=2, conversion_form=3, mask_form=4, allocated_form=5, &
        pointer_form=6, string_form=7, size_form=8, cobound_form=9, index_form=10, team_form=11, &
        image_form=12, mold_form=13, extrema_form=14, shape_form=15, count_form=16, reduction_form=17, z_form=18, &
        xy_form=19, yx_form=20, angle_form=21, ab_form=22, ap_form=23, xs_form=24, xi_form=25, &
        complex_form=26, logical_form=27, char_kind_form=28, int_kind_form=29, logical_kind_form=30, real_kind_form=31, &
        reshape_form=32, string_kind_form=33, search_form=34, set_form=35, repeat_form=36, &
        lexical_form=37, code_form=38, character_form=39
    type(argument_form), parameter :: forms(*)=[ &
        argument_form(1,[character(16)::'a',empty(2:)]), &
        argument_form(1,[character(16)::'x',empty(2:)]), &
        argument_form(1,[character(16)::'a','kind',empty(3:)]), &
        argument_form(1,[character(16)::'mask','dim',empty(3:)]), &
        argument_form(1,[character(16)::'array',empty(2:)],1,'scalar'), &
        argument_form(1,[character(16)::'pointer','target',empty(3:)]), &
        argument_form(1,[character(16)::'string',empty(2:)]), &
        argument_form(1,[character(16)::'array','dim','kind',empty(4:)]), &
        argument_form(1,[character(16)::'coarray','dim','kind',empty(4:)]), &
        argument_form(2,[character(16)::'coarray','sub','team',empty(4:)],3,'team_number'), &
        argument_form(0,[character(16)::'team',empty(2:)],1,'team_number'), &
        argument_form(0,[character(16)::'coarray','dim','team',empty(4:)]), &
        argument_form(0,[character(16)::'mold',empty(2:)]), &
        argument_form(required=2,variadic=.true.), &
        argument_form(1,[character(16)::'source','kind',empty(3:)]), &
        argument_form(1,[character(16)::'mask','dim','kind',empty(4:)]), &
        argument_form(1,[character(16)::'array','dim','mask',empty(4:)],positional=reduction_slots), &
        argument_form(1,[character(16)::'z',empty(2:)]), &
        argument_form(2,[character(16)::'x','y',empty(3:)]), &
        argument_form(2,[character(16)::'y','x',empty(3:)]), &
        argument_form(2,[character(16)::'y','x',empty(3:)],unary_form=x_form), &
        argument_form(2,[character(16)::'a','b',empty(3:)]), &
        argument_form(2,[character(16)::'a','p',empty(3:)]), &
        argument_form(2,[character(16)::'x','s',empty(3:)]), &
        argument_form(2,[character(16)::'x','i',empty(3:)]), &
        argument_form(1,[character(16)::'x','y','kind',empty(4:)],positional=complex_slots), &
        argument_form(1,[character(16)::'l','kind',empty(3:)]), &
        argument_form(1,[character(16)::'name',empty(2:)]), &
        argument_form(1,[character(16)::'r',empty(2:)]), &
        argument_form(1,[character(16)::'bits',empty(2:)]), &
        argument_form(0,[character(16)::'p','r','radix',empty(4:)]), &
        argument_form(2,[character(16)::'source','shape','pad','order',empty(5:)]), &
        argument_form(1,[character(16)::'string','kind',empty(3:)]), &
        argument_form(2,[character(16)::'string','substring','back','kind',empty(5:)]), &
        argument_form(2,[character(16)::'string','set','back','kind',empty(5:)]), &
        argument_form(2,[character(16)::'string','ncopies',empty(3:)]), &
        argument_form(2,[character(16)::'string_a','string_b',empty(3:)]), &
        argument_form(1,[character(16)::'c','kind',empty(3:)]), &
        argument_form(1,[character(16)::'i','kind',empty(3:)])]

    integer, parameter, public :: no_check=0, size_check=1, present_check=2, allocated_check=3, &
        associated_check=4, kind_check=5, rank_check=6, shape_check=7, lbound_check=8, ubound_check=9, &
        logical_check=10, count_check=11, numeric_check=12, ordered_check=13, abs_check=14, &
        real_complex_check=15, real_check=16, complex_check=17, sqrt_check=18, log_check=19, &
        unit_check=20, real_unit_check=21, positive_check=22, gamma_check=23, dim_check=24, sign_check=25, &
        remainder_check=26, hypot_check=27, atan_check=28, angle_check=29, nearest_check=30, scale_check=31, &
        dprod_check=32, rounding_check=33, conversion_check=34, cmplx_check=35, logical_conversion_check=36, &
        extrema_check=37, select_char_check=38, select_int_check=39, select_logical_check=40, select_real_check=41, &
        huge_check=42, reshape_check=43, adjust_check=44, trim_check=45, repeat_check=46, length_check=47, &
        trimmed_check=48, search_check=49, lexical_check=50, code_check=51, char_check=52, achar_check=53
    type intrinsic_entry
        character(32) :: name
        integer :: family
        integer :: rule=no_rule, form=0, check=no_check
    end type
    include 'intrinsics.inc'
    integer, parameter :: modeled_count=count(procedures%rule/=no_rule)
contains
    ! Only modeled functions have a known evaluation class. The result
    ! rules below are shared solely by elemental specifics.
    pure logical function elemental_function(self)
        type(intrinsic_entry), intent(in) :: self
        select case(self%rule)
        case(absolute_value,real_complex_result,to_real,to_integer,extremum,real_result,imaginary_part, &
             complex_result,arithmetic_pair,real_pair,double_pair,angle_result,round_real,round_integer, &
             to_double,to_complex,to_logical,ieee_predicate,adjust_string,character_integer,search_result, &
             character_result,lexical_result)
            elemental_function=.true.
        case default
            elemental_function=.false.
        end select
    end function

    pure integer function module_function(provider,name) result(id)
        character(*), intent(in) :: provider,name
        id=0
        if (provider/='ieee_arithmetic') return
        id=intrinsic_id(name,modeled_only=.true.)
        if (id/=0) then
            if (procedures(id)%family/=ieee_procedure) id=0
        end if
    end function

    ! Both ranges are sorted independently. Expression inference can
    ! stop after the first; the linker and formatter use the entire set.
    pure integer function intrinsic_id(name, modeled_only) result(id)
        character(*), intent(in) :: name
        logical, optional, intent(in) :: modeled_only
        id=search(name,1,modeled_count)
        if (id/=0) return
        if (present(modeled_only)) then
            if (modeled_only) return
        end if
        id=search(name,modeled_count+1,size(procedures))
    end function

    pure integer function search(name,first,last) result(id)
        character(*), intent(in) :: name
        integer, intent(in) :: first,last
        integer :: lo,hi,mid
        id=0
        lo=first
        hi=last
        do while(lo<=hi)
            mid=(lo+hi)/2
            if (name==procedures(mid)%name) then
                id=mid
                return
            else if (name<procedures(mid)%name) then
                hi=mid-1
            else
                lo=mid+1
            end if
        end do
    end function

    pure logical function intrinsic_name(name)
        character(*), intent(in) :: name
        intrinsic_name=intrinsic_id(name)/=0
    end function
end module intrinsic_catalog
