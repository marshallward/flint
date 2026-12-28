! Decode transfer controls once and expand a guarded write into its
! possible completion phases. Each event starts from the same context.
module io_effects
    use semantic_views, only: semantic_source
    use region_model, only: region_list
    use declarations, only: span
    use array_specs, only: literal_bound
    use type_facts, only: selector
    use flint_statements, only: stmt_read, stmt_write, stmt_wait
    use flint_roles, only: role_unit, role_id, role_wait_id, role_asynchronous, role_input, role_size, &
        role_inquiry_result, role_iomsg, role_newunit, role_iostat, role_iolength
    use flint_effects, only: statement_effects, effect_event, effect_define, effect_undefine, &
        phase_success, phase_error, phase_completion, phase_eof, phase_eor
    implicit none
    private
    public :: transfer_mode

    type transfer_mode
        logical :: asynchronous=.false., synchronous=.true.
    contains
        procedure :: read_controls
        procedure :: definitions
    end type
contains
    subroutine read_controls(self,v,regions,kind,shift,result)
        class(transfer_mode), intent(out) :: self
        type(semantic_source), intent(in) :: v
        type(region_list), intent(in) :: regions
        integer, intent(in) :: kind,shift
        type(statement_effects), intent(inout) :: result
        integer :: k,i
        do k=1,regions%count
            associate(b=>regions%items(k)%tokens)
                select case(regions%items(k)%role)
                case(role_unit)
                    if (literal_bound(v,span(b%first+shift,b%last+shift),i)) result%unit_number=max(-1,i)
                case(role_id,role_wait_id)
                    result%transfer_id=-1
                case(role_asynchronous)
                    if (kind/=stmt_read.and.kind/=stmt_write) cycle
                    ! A runtime value permits both completion modes.
                    self%asynchronous=.true.
                    if (b%first/=b%last) cycle
                    i=b%first+shift
                    select case(selector(v,v%lo(i),v%hi(i)))
                    case("'no'",'"no"')
                        self%asynchronous=.false.
                    case("'yes'",'"yes"')
                        self%synchronous=.false.
                    end select
                end select
            end associate
        end do
    end subroutine

    subroutine definitions(self,result,base,kind,role)
        class(transfer_mode), intent(in) :: self
        type(statement_effects), intent(inout) :: result
        type(effect_event), intent(in) :: base
        integer, intent(in) :: kind,role
        select case(role)
        case(role_input,role_size)
            ! Explicit list items and implicit namelist members share
            ! these phases. SIZE= also supplies a count at end of record.
            if (self%asynchronous) then
                call add(effect_undefine,base%phase,.true.)
                call add(effect_define,phase_completion,.true.)
            end if
            if (self%synchronous) then
                call add(effect_define,phase_success,role/=role_size)
                if (role==role_size) call add(effect_define,phase_eor)
            end if
            if (role/=role_size) then
                call add(effect_undefine,phase_error)
                call add(effect_undefine,phase_eof)
            end if
        case(role_inquiry_result)
            call add(effect_define,phase_success,.true.)
            call add(effect_undefine,phase_success,.true.)
            call add(effect_undefine,phase_error)
        case(role_iomsg)
            call add(effect_define,phase_error)
            if (kind==stmt_read.or.kind==stmt_wait) then
                call add(effect_define,phase_eof)
                call add(effect_define,phase_eor)
            end if
        case(role_id,role_newunit)
            call add(effect_define,phase_success)
            if (role==role_id) call add(effect_undefine,phase_error)
        case(role_iostat,role_iolength)
            call add(effect_define,base%phase)
        end select
    contains
        subroutine add(op,phase,possible)
            integer, intent(in) :: op,phase
            logical, optional, intent(in) :: possible
            type(effect_event) :: event
            event=base
            event%operation=op
            event%phase=phase
            if (present(possible)) event%possible=event%possible.or.possible
            call result%append(event)
        end subroutine
    end subroutine
end module io_effects
