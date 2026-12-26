! Grammar requirements at an expression site. A category/shape conflict
! is useful evidence; agreement does not establish constant expression
! status, definability, pointer association or generic resolution.
module expression_requirements
    use type_facts, only: type_fact, kind_default
    use declared_types, only: unknown,whole,boolean,string_type,floating,cmplx_type
    use syntax, only: statement
    use declarations, only: spelling
    use semantic_views, only: semantic_source
    use expression_regions, only: expression_region
    use flint_roles, only: role_access, role_acquired_lock, role_action, role_advance, role_allocate, &
        role_asynchronous, role_bind_name, role_blank, role_case_lower, role_case_upper, role_case_value, &
        role_condition, role_cosubscript, role_data_object, role_data_repeat, role_data_value, role_deallocate, &
        role_decimal, role_delim, role_encoding, role_errmsg, role_file, role_form, role_goto_index, role_id, &
        role_image_set, role_initializer, role_input, role_iolength, role_iomsg, role_iostat, role_kind, &
        role_label_variable, role_leading_zero, role_length, role_lhs, role_loop_end, role_loop_start, role_loop_step, &
        role_loop_variable, role_lower_bound, role_lower_cobound, role_mask, role_mold, role_new_index, role_newunit, &
        role_nullify, role_pad, role_parameter, role_pointer, role_pos, role_position, role_quiet, role_rank, role_rec, &
        role_recl, role_return_code, role_round, role_sign, role_size, role_source, role_stat, role_status, &
        role_target, role_team_number, role_unit, role_until_count, role_upper_bound, role_upper_cobound, role_wait_id
    use flint_statements, only: stmt_allocate, stmt_arithmetic_if, stmt_branch, stmt_change, stmt_enumerator, &
        stmt_read, stmt_type_parameter, stmt_where, stmt_where_stmt, stmt_write
    implicit none
    private
    public :: expression_requirement, read_requirement
    integer, parameter, public :: requirement_unknown=0, requirement_conflict=1, requirement_agrees=2
    ! Requirements are sets of admissible types and ranks, distinct from
    ! inferred categories and exact ranks. Zero imposes no restriction.
    integer, parameter, public :: require_any=0, require_integer=1, require_logical=2, &
        require_character=3, require_numeric=4, require_ordered=5, require_real=6, require_complex=7, &
        require_real_complex=8, require_integer_real=9
    integer, parameter, public :: require_scalar=1, require_array=2, require_scalar_or_vector=3
    character(12), parameter, public :: requirement_category(0:9) = [character(12) :: &
        '', 'integer', 'logical', 'character', 'numeric', 'ordered', 'real', 'complex', 'real_complex', 'integer_real']
    character(11), parameter, public :: requirement_rank(0:3) = [character(11) :: &
        '', 'scalar', 'array', 'scalar_or_1']
    type expression_requirement
        integer :: rule=0
        integer :: category=require_any, rank=require_any
        logical :: variable=.false.,constant=.false.,default_kind=.false.
    contains
        procedure :: compare
        procedure :: assess
    end type
contains
    function compare(self,fact) result(verdict)
        class(expression_requirement), intent(in) :: self
        type(type_fact), intent(in) :: fact
        character(8) :: verdict
        character(8), parameter :: labels(0:2)=[character(8) :: 'unknown','conflict','agrees']
        verdict=labels(self%assess(fact))
    end function

    pure integer function assess(self,fact) result(verdict)
        class(expression_requirement), intent(in) :: self
        type(type_fact), intent(in) :: fact
        logical :: known
        verdict=requirement_conflict
        known=fact%category/=unknown
        if (known) then
            select case(self%category)
            case (require_integer)
                if (fact%category/=whole) return
            case (require_logical)
                if (fact%category/=boolean) return
            case (require_character)
                if (fact%category/=string_type) return
            case (require_numeric)
                if (.not.any(fact%category==[whole,floating,cmplx_type])) return
            case (require_ordered)
                if (.not.any(fact%category==[whole,floating,string_type])) return
            case (require_real)
                if (fact%category/=floating) return
            case (require_complex)
                if (fact%category/=cmplx_type) return
            case (require_real_complex)
                if (.not.any(fact%category==[floating,cmplx_type])) return
            case (require_integer_real)
                if (.not.any(fact%category==[whole,floating])) return
            end select
        end if
        select case(self%rank)
        case (require_scalar)
            if (fact%rank>0) return
        case (require_array)
            if (fact%rank==0) return
        case (require_scalar_or_vector)
            if (fact%rank>1) return
        end select
        verdict=requirement_unknown
        if (self%rank/=require_any.and.fact%rank<0) return
        if (self%category/=require_any.and..not.known) return
        if (self%default_kind.and.fact%kind_form/=kind_default) return
        if (self%category/=require_any.or.self%rank/=require_any) verdict=requirement_agrees
    end function

    subroutine read_requirement(v,item,r,e)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: item
        type(expression_region), intent(in) :: r
        type(expression_requirement), intent(out) :: e
        integer :: kind
        kind=item%kind
        if (item%action/=0.and.r%role /= role_condition) kind = item%action_kind
        select case(r%role)
        case (role_condition, role_mask, role_quiet)
            e=expression_requirement(1025,require_logical,require_scalar)
            if (kind == stmt_arithmetic_if) e = expression_requirement(1028,require_numeric,require_scalar)
            if (kind == stmt_where .or. kind == stmt_where_stmt) e%rank = require_array
            if (kind == stmt_branch) e%rank = require_any
        case (role_lhs, role_input)
            e=expression_requirement(902,variable=.true.)
        case (role_nullify)
            e=expression_requirement(943,variable=.true.)
        case (role_allocate, role_deallocate)
            e=expression_requirement(934,variable=.true.)
        case (role_pointer, role_target)
            e%rule=1034
            e%variable=r%role == role_pointer
        case (role_stat)
            e=expression_requirement(946,require_integer,require_scalar,variable=.true.)
        case (role_errmsg)
            e=expression_requirement(931,require_character,require_scalar,variable=.true.,default_kind=.true.)
        case (role_iomsg)
            e=expression_requirement(1207,require_character,require_scalar,variable=.true.,default_kind=.true.)
        case (role_newunit, role_iolength, role_iostat, role_size, role_id, role_label_variable)
            e=expression_requirement(907,require_integer,require_scalar,variable=.true.)
            if (r%role == role_id) e%rule=1214
        case (role_acquired_lock)
            e=expression_requirement(904,require_logical,require_scalar,variable=.true.)
        case (role_source, role_mold)
            e%rule=932
        case (role_unit)
            e%rule=1201
            if (kind /= stmt_read .and. kind /= stmt_write) e = expression_requirement(1202,require_integer,require_scalar)
        case (role_file)
            e=expression_requirement(1206,require_character,require_scalar,default_kind=.true.)
        case (role_advance, role_asynchronous, role_blank, role_decimal, role_delim, role_pad, role_round, role_sign, &
              role_access, role_action, role_encoding, role_form, role_position, role_status, role_leading_zero)
            e=expression_requirement(1026,require_character,require_scalar,default_kind=.true.)
        case (role_bind_name)
            e=expression_requirement(1031,require_character,require_scalar,constant=.true.,default_kind=.true.)
        case (role_kind, role_rank, role_data_repeat)
            e=expression_requirement(1032,require_integer,require_scalar,constant=.true.)
            if (r%role == role_data_repeat) e%rule=847
        case (role_parameter, role_data_value)
            e=expression_requirement(1030,constant=.true.)
            if (r%role == role_data_value) e%rule=848
        case (role_data_object)
            e=expression_requirement(842,variable=.true.)
            if (r%implied_index/=0) e%rule=844
        case (role_initializer)
            if (allocated(item%decl)) then
                if (spelling(v%text,v%lo,v%hi,r%tokens%first-1)=='=') e=expression_requirement(1030,constant=.true.)
            else if (kind == stmt_enumerator .or. kind == stmt_type_parameter) then
                e=expression_requirement(1032,require_integer,require_scalar,constant=.true.)
            end if
        case (role_length, role_lower_bound, role_upper_bound, role_lower_cobound, role_upper_cobound)
            e=expression_requirement(1029,require_integer,require_scalar)
            if (kind == stmt_allocate .or. kind == stmt_change) e%rule = 1027
            if (r%role == role_lower_bound.or.r%role == role_upper_bound) then
                e%rank=require_scalar_or_vector
                e%rule=1027
            end if
        case (role_loop_variable)
            e=expression_requirement(1124,require_integer,require_scalar,variable=.true.)
            if (r%data_set/=0) e=expression_requirement(845,require_integer,require_scalar,variable=.true.)
        case (role_loop_start, role_loop_end, role_loop_step)
            e=expression_requirement(1027,require_integer,require_scalar)
            if (r%data_set/=0) e%constant=.true.
        case (role_image_set)
            e=expression_requirement(1171,require_integer,require_scalar_or_vector)
        case (role_cosubscript, role_team_number, role_new_index, role_until_count, role_rec, role_pos, role_recl, &
              role_goto_index, role_return_code, role_wait_id)
            e=expression_requirement(1027,require_integer,require_scalar)
        case (role_case_lower, role_case_upper, role_case_value)
            e=expression_requirement(1149,rank=require_scalar,constant=.true.)
        end select
    end subroutine
end module
