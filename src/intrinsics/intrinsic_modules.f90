! Intrinsic module parameters (F2023 clauses 16 and 18). An index is
! an entity identity for this link, never the value of a kind parameter.
module intrinsic_modules
    implicit none
    private
    public :: parameter_id, parameter_rank, character_parameter, parameter_name
    integer, parameter, public :: unspecified_module=0, intrinsic_module=1, nonintrinsic_module=2

    character(32), parameter :: env_vectors(*) = [character(32) :: &
        'character_kinds', 'integer_kinds', 'logical_kinds', 'real_kinds']
    character(32), parameter :: environment(*) = [character(32) :: env_vectors, &
        'atomic_int_kind', 'atomic_logical_kind', 'character_storage_size', &
        'error_unit', 'file_storage_size', 'input_unit', 'output_unit', 'numeric_storage_size', &
        'current_team', 'initial_team', 'parent_team', 'int8', 'int16', 'int32', 'int64', &
        'real16', 'real32', 'real64', 'real128', 'logical8', 'logical16', 'logical32', 'logical64', &
        'iostat_end', 'iostat_eor', 'iostat_inquire_internal_unit', &
        'stat_failed_image', 'stat_locked', 'stat_locked_other_image', &
        'stat_stopped_image', 'stat_unlocked', 'stat_unlocked_failed_image']
    character(32), parameter :: c_binding(*) = [character(32) :: &
        'c_int', 'c_short', 'c_long', 'c_long_long', 'c_signed_char', 'c_size_t', &
        'c_int8_t', 'c_int16_t', 'c_int32_t', 'c_int64_t', 'c_intptr_t', 'c_ptrdiff_t', &
        'c_int_least8_t', 'c_int_least16_t', 'c_int_least32_t', 'c_int_least64_t', &
        'c_int_fast8_t', 'c_int_fast16_t', 'c_int_fast32_t', 'c_int_fast64_t', 'c_intmax_t', &
        'c_float', 'c_double', 'c_long_double', 'c_float_complex', 'c_double_complex', &
        'c_long_double_complex', 'c_bool', 'c_char']
    character(32), parameter :: c_characters(*) = [character(32) :: &
        'c_null_char', 'c_alert', 'c_backspace', 'c_form_feed', 'c_new_line', &
        'c_carriage_return', 'c_horizontal_tab', 'c_vertical_tab']
contains
    integer function parameter_id(provider, name) result(id)
        character(*), intent(in) :: provider, name
        id = 0
        select case(provider)
        case ('iso_fortran_env')
            id = findloc(environment, name, dim=1)
        case ('iso_c_binding')
            if (len(name)<3) return
            if (name(:2)/='c_') return
            id = findloc(c_binding, name, dim=1)
            if (id > 0) then
                id = size(environment) + id
            else
                id = findloc(c_characters, name, dim=1)
                if (id > 0) id = size(environment) + size(c_binding) + id
            end if
        end select
    end function

    function parameter_name(id) result(name)
        integer, intent(in) :: id
        character(48) :: name
        integer :: c
        name = ''
        if (id <= 0) return
        c = id - size(environment)
        if (c <= 0) then
            name = 'iso_fortran_env::'//trim(environment(id))
        else if (c <= size(c_binding)) then
            name = 'iso_c_binding::'//trim(c_binding(c))
        else if (c <= size(c_binding) + size(c_characters)) then
            name = 'iso_c_binding::'//trim(c_characters(c-size(c_binding)))
        end if
    end function

    logical function character_parameter(id)
        integer, intent(in) :: id
        character_parameter = id > size(environment) + size(c_binding)
    end function

    integer function parameter_rank(id) result(rank)
        integer, intent(in) :: id
        rank = merge(1, 0, id <= size(env_vectors))
    end function
end module intrinsic_modules
