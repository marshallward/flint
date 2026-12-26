! Project executable statement readers onto ordered grammar parts.
module execution_forms
    use semantic_views, only: semantic_source
    use declarations, only: span
    use token_syntax, only: next_field
    use form_model, only: statement_form, append_part, implied_parts
    use syntax, only: statement
    use control_syntax, only: control_header, read_control, selector_spec, next_selector, loop_control, read_loop, &
                             goto_spec, read_goto, stop_spec, read_stop
    use concurrent_syntax, only: concurrent_header, read_concurrent
    use array_specs, only: array_spec, read_array_spec
    use coarray_syntax, only: coshape_spec, read_coshape
    use action_syntax, only: call_spec, read_call, actual_arg, next_actual, assignment_spec, read_assignment, &
                             allocation_list, allocation_item, read_allocation
    use io_syntax, only: io_statement, io_control, read_io
    use image_syntax, only: image_statement, image_operand, read_image
    use flint_statements, only: stmt_allocate, stmt_assignment, stmt_associate, stmt_backspace, stmt_branch, &
        stmt_call, stmt_change, stmt_close, stmt_critical, stmt_deallocate, stmt_do, stmt_end_construct, &
        stmt_endfile, stmt_error_stop, stmt_event_post, stmt_event_wait, stmt_flush, stmt_forall, &
        stmt_forall_stmt, stmt_form_team, stmt_goto, stmt_guard, stmt_if, stmt_if_stmt, stmt_inquire, stmt_lock, &
        stmt_notify_wait, stmt_nullify, stmt_open, stmt_print, stmt_read, stmt_return, stmt_rewind, stmt_select, &
        stmt_stop, stmt_sync_all, stmt_sync_images, stmt_sync_memory, stmt_sync_team, stmt_unlock, stmt_wait, &
        stmt_where, stmt_where_stmt, stmt_write
    use flint_roles, only: role_allocate, role_deallocate, role_input, role_label, role_nullify
    implicit none
    private
    public :: execution_form
contains
    subroutine execution_form(v,st,s,f)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:)
        integer, intent(in) :: s
        type(statement_form), intent(inout) :: f
        integer :: a,b,k,kind
        logical :: ok

        a = st(s)%code
        b = v%stmt(s+1)
        kind = st(s)%kind
        ok = .true.
        select case (kind)
        case (stmt_allocate, stmt_deallocate, stmt_nullify)
            call allocation_parts()
        case (stmt_print, stmt_write, stmt_read, stmt_open, stmt_close, stmt_inquire, stmt_flush, &
              stmt_wait, stmt_rewind, stmt_backspace, stmt_endfile)
            call io_parts()
        case (stmt_change, stmt_critical, stmt_sync_all, stmt_sync_memory, stmt_sync_images, stmt_sync_team, &
              stmt_form_team, stmt_lock, stmt_unlock, stmt_event_post, stmt_event_wait, stmt_notify_wait)
            call image_parts()
        case (stmt_end_construct)
            if (f%rule == 1114) call image_parts()
        case (stmt_do, stmt_forall, stmt_forall_stmt)
            call loop_parts()
        case (stmt_if, stmt_if_stmt, stmt_where, stmt_where_stmt, stmt_select, stmt_associate, stmt_branch, stmt_guard)
            call control_parts()
        case (stmt_stop, stmt_error_stop)
            block
                type(stop_spec) :: stop
                stop = read_stop(v,a,b)
                f%rule = merge(1162,1163,kind == stmt_stop)
                ok = stop%complete
                if (stop%code%first /= 0) call append_part(f,a,b,ok,'stop_code',1164,stop%code%first,stop%code%last)
                if (stop%quiet%first /= 0) call append_part(f,a,b,ok,'quiet',0,stop%quiet%first,stop%quiet%last)
            end block
        case (stmt_goto)
            block
                type(goto_spec) :: jump
                jump = read_goto(v,a,b)
                if (jump%variable /= 0) return
                f%rule = merge(1160,1159,jump%index%first /= 0)
                ok = jump%complete
                if (jump%labels%first /= 0) call append_part(f,a,b,ok,'labels',0,jump%labels%first,jump%labels%last)
                if (jump%index%first /= 0) call append_part(f,a,b,ok,'goto_index',0,jump%index%first,b)
            end block
        case (stmt_return)
            f%rule = 1545
            if (a < b) call append_part(f,a,b,ok,'return_code',0,a+1,b)
        case (stmt_call)
            call call_parts()
        case (stmt_assignment)
            block
                type(assignment_spec) :: spec
                spec = read_assignment(v, a, b)
                f%rule = merge(1034, 1033, spec%pointer)
                if (spec%lhs%first == 0) return
                if (spec%pointer) then
                    k = spec%lhs%last
                    if (spec%bounds%first /= 0) k = spec%bounds%first-1
                    call append_part(f,a,b,ok,'pointer_object', 0, a, k)
                    if (spec%bounds%first /= 0) call bounds(k+1, spec%lhs%last, .true.)
                    call append_part(f,a,b,ok,'target', 0, spec%rhs%first, b)
                end if
            end block
            if (st(st(s)%parent)%kind == stmt_where) call append_part(f,a,b,ok,'where_assignment', 1046, a, b)
            if (st(st(s)%parent)%kind == stmt_forall) call append_part(f,a,b,ok,'forall_assign', 1054, a, b)
        end select
        f%complete=ok.and.f%rule/=0
    contains
        subroutine loop_parts()
            type(loop_control) :: loop
            type(concurrent_header) :: header
            type(span) :: field
            integer :: cursor, count
            if (kind == stmt_do) then
                loop = read_loop(v,a,b)
                f%rule = merge(1121,1122,loop%label /= 0)
                if (loop%label /= 0) call append_part(f,a,b,ok,'label',0,loop%label,loop%label)
                ok = loop%complete
                if (loop%variable /= 0) then
                    call append_part(f,a,b,ok,'do_variable',1124,loop%variable,loop%variable)
                    cursor = loop%limits%first
                    count = 0
                    do while (next_field(v,cursor,b,field))
                        count = count+1
                        call append_part(f,a,b,ok,'limit',0,field%first,field%last)
                    end do
                    if (cursor /= 0 .or. count < 2 .or. count > 3) ok = .false.
                end if
                if (loop%condition%first /= 0) call append_part(f,a,b,ok,'condition',0,loop%condition%first,loop%condition%last)
                if (loop%concurrent == 0) return
            else
                f%rule = merge(1052,1056,kind == stmt_forall)
            end if
            call read_concurrent(v,s,st(s),header)
            ok = header%complete
            if (ok) call append_part(f,a,b,ok,'header',1125,header%tokens%first,header%tokens%last)
            if (kind == stmt_forall_stmt) call append_part(f,a,b,ok,'forall_assign',1054,st(s)%action,b)
        end subroutine

        subroutine control_parts()
            type(control_header) :: h
            type(selector_spec) :: selector
            type(span) :: field
            integer :: cursor
            h = read_control(v,kind,a,b)
            f%rule = h%rule
            ok = h%complete
            if (h%contents%first == 0) return
            associate (x => h%contents%first, y => h%contents%last)
                select case (h%rule)
                case (1103,1151,1155)
                    cursor = x
                    do while (next_selector(v,cursor,y,selector))
                        if (kind == stmt_associate .and. selector%name == 0) ok = .false.
                        if (kind == stmt_select .and. cursor /= 0) ok = .false.
                        associate (value => selector%value)
                            if (kind == stmt_associate) then
                                call append_part(f,a,b,ok,'association',1104,selector%name,value%last,value%first,value%last)
                            else
                                call append_part(f,a,b,ok,'selector',1105,value%first,value%last)
                            end if
                        end associate
                    end do
                    if (cursor /= 0) ok = .false.
                case (1143)
                    call append_part(f,a,b,ok,'case_expr',1146,x,y)
                case (1144)
                    cursor = x
                    do while (next_field(v,cursor,y,field))
                        call append_part(f,a,b,ok,'case_range',1148,field%first,field%last)
                    end do
                    if (cursor /= 0) ok = .false.
                case (1152)
                    call append_part(f,a,b,ok,'rank',0,x,y)
                case (1156)
                    call append_part(f,a,b,ok,'type_spec',0,x,y)
                case (1042,1044,1048)
                    call append_part(f,a,b,ok,'mask',1047,x,y)
                case default
                    call append_part(f,a,b,ok,'condition',0,x,y)
                end select
            end associate
            if (st(s)%action > 0) call append_part(f,a,b,ok,'action',merge(1046,0,kind == stmt_where_stmt),st(s)%action,b)
        end subroutine

        subroutine io_parts()
            type(io_statement) :: io
            type(io_control) :: control
            type(span) :: field
            integer :: cursor
            io = read_io(v, kind, a, b)
            f%rule = io%rule
            do while (io%next(v, control))
                associate (x => control%tokens, value => control%value)
                    call append_part(f,a,b,ok,'io_control', io%control_rule, x%first, x%last, value%first, value%last)
                end associate
            end do
            if (.not. io%complete()) ok = .false.
            cursor = io%items%first
            do while (next_field(v, cursor, io%items%last, field))
                call append_part(f,a,b,ok,role_label(io%transfer), merge(1216,1217,io%transfer == role_input), &
                    field%first, field%last)
                call implied_parts(v,f,a,b,ok,field,.false.,0)
            end do
            if (cursor /= 0) ok = .false.
        end subroutine

        subroutine image_parts()
            type(image_statement) :: spec
            type(image_operand) :: entry
            type(coshape_spec) :: co
            spec = read_image(v, kind, a, b)
            f%rule = spec%rule
            do while (spec%next(v, entry))
                if (entry%coshape%first /= 0) then
                    call read_coshape(v, entry%coshape, co)
                    if (.not. co%complete) ok = .false.
                end if
                associate (x => entry%tokens, value => entry%value)
                    call append_part(f,a,b,ok,role_label(entry%role), entry%rule, x%first, x%last, value%first, value%last)
                end associate
            end do
            if (.not. spec%complete()) ok = .false.
        end subroutine

        subroutine call_parts()
            type(call_spec) :: spec
            type(actual_arg) :: arg
            integer :: cursor
            f%rule = 1521
            spec = read_call(v, a, b)
            if (spec%procedure_name == 0) then
                ok = .false.
                return
            end if
            call append_part(f,a,b,ok,'designator', 1522, a+1, spec%designator%last, spec%procedure_name, spec%procedure_name)
            cursor = spec%arguments%first
            do while (next_actual(v, cursor, spec%arguments%last, arg))
                call append_part(f,a,b,ok,'actual_arg', 1523, arg%tokens%first, arg%tokens%last, arg%value%first, &
                    arg%value%last)
                if (arg%alternate) call append_part(f,a,b,ok,'alt_return', 1525, arg%value%first, arg%value%last)
            end do
            if (cursor /= 0) ok = .false.
        end subroutine

        subroutine allocation_parts()
            type(allocation_list) :: objects
            type(allocation_item) :: entry
            type(coshape_spec) :: co
            objects = read_allocation(v, kind, a, b)
            f%rule = objects%rule
            if (objects%type_spec%first /= 0) call append_part(f,a,b,ok,'type_spec', 0, objects%type_spec%first, &
                objects%type_spec%last)
            do while (objects%next(v, entry))
                associate (x => entry%tokens%first, y => entry%tokens%last, value => entry%value)
                    select case (entry%role)
                    case (role_allocate)
                        call append_part(f,a,b,ok,'allocation', 933, x, y, value%first, value%last)
                        if (entry%shape%first /= 0) call bounds(entry%shape%first, entry%shape%last, .false.)
                        if (entry%coshape%first /= 0) then
                            call read_coshape(v, entry%coshape, co, allocation=.true.)
                            if (.not. co%complete) ok = .false.
                            call append_part(f,a,b,ok,'allocate_coshape', 940, entry%coshape%first+1, y-1)
                        end if
                    case (role_deallocate)
                        call append_part(f,a,b,ok,'allocate_object', 934, x, y)
                    case (role_nullify)
                        call append_part(f,a,b,ok,'pointer_object', 943, x, y)
                    case default
                        if (kind == stmt_allocate) then
                            call append_part(f,a,b,ok,'alloc_opt', 930, x, y, value%first, y)
                        else
                            call append_part(f,a,b,ok,'dealloc_opt', 945, x, y, value%first, y)
                        end if
                    end select
                end associate
            end do
            if (.not. objects%complete()) ok = .false.
        end subroutine

        subroutine bounds(x,y,pointer)
            integer, intent(in) :: x,y
            logical, intent(in) :: pointer
            type(array_spec) :: spec
            integer :: n,z
            call read_array_spec(v,span(x,y),spec,allocation=.not.pointer,pointer_bounds=pointer)
            if (.not.spec%complete) then
                ok=.false.
                return
            end if
            do n=1,size(spec%dims)
                associate(d=>spec%dims(n))
                    if (pointer) then
                        z=max(d%colon,d%upper%last)
                        call append_part(f,a,b,ok,'pointer_bound',d%rule,d%lower%first,z,d%lower%first,d%lower%last)
                    else if (d%lower%first/=0) then
                        call append_part(f,a,b,ok,'lower_bound',merge(937,936,spec%vector_rule/=0),d%lower%first,d%lower%last)
                    end if
                    if (d%upper%first/=0) call append_part(f,a,b,ok,'upper_bound',merge(939,938,spec%vector_rule/=0), &
                        d%upper%first,d%upper%last)
                end associate
            end do
        end subroutine
    end subroutine execution_form
end module execution_forms
