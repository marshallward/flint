! Top-level expression slots in a classified statement. All indices refer
! to the same semantic view as the statement, never to physical lexemes.
module expression_regions
    use declarations, only: span, spelling, keyword_length
    use declarations, only: attr_dimension, attr_codimension, attr_rank, attr_bind
    use syntax, only: statement
    use expansion, only: semantic_source
    use control_syntax, only: control_header, read_control, selector_spec, next_selector, loop_control, read_loop, &
                             goto_spec, read_goto, stop_spec, read_stop, implied_do_spec, read_implied_do
    use concurrent_syntax, only: concurrent_header, read_concurrent
    use coarray_syntax, only: coshape_spec, read_coshape
    use array_specs, only: array_spec, read_array_spec
    use token_syntax, only: find_separator => separator, closing
    use action_syntax, only: call_spec, read_call, actual_arg, next_actual, assignment_spec, read_assignment, &
                             allocation_list, allocation_item, read_allocation
    use io_syntax, only: io_statement, io_control, read_io
    use image_syntax, only: image_statement, image_operand, read_image
    use attribute_objects, only: object_list, attribute_object, read_objects
    use specification_syntax, only: implicit_spec, next_implicit, data_set, next_set, data_constant, next_constant, &
                                    equivalence_object, next_equivalence, next_storage_object
    use type_selectors, only: type_selector, read_selector
    use procedure_headers, only: header_spec, read_procedure_header, language_binding
    use flint_roles, only: role_argument, role_assigned_label, role_association, role_bind_name, role_callee, &
        role_case_lower, role_case_upper, role_case_value, role_condition, role_cosubscript, role_data_object, &
        role_data_repeat, role_data_value, role_goto_index, role_initializer, role_input, role_kind, &
        role_label_variable, role_length, role_lhs, role_loop_end, role_loop_start, role_loop_step, &
        role_loop_variable, role_lower_bound, role_lower_cobound, role_mask, role_none, role_notify, role_output, &
        role_parameter, role_pause_code, role_pointer, role_quiet, role_rank, role_return_code, role_rhs, &
        role_select_case, role_select_source, role_selector, role_stat, role_stop_code, role_target, role_team, &
        role_team_association, role_team_number, role_type_parameter, role_type_source, role_upper_bound, &
        role_upper_cobound
    use flint_statements, only: stmt_allocatable, stmt_arithmetic_if, stmt_assignment, stmt_associate, &
        stmt_asynchronous, stmt_bind, stmt_block, stmt_block_data, stmt_branch, stmt_change, stmt_close, &
        stmt_codimension, stmt_common, stmt_contains, stmt_contiguous, stmt_critical, stmt_data, stmt_declaration, &
        stmt_dimension, stmt_do, stmt_empty, stmt_end, stmt_end_block_data, stmt_end_construct, stmt_endfile, &
        stmt_entry, stmt_enum, stmt_enumeration, stmt_enumerator, stmt_equivalence, stmt_event_post, stmt_event_wait, &
        stmt_external, stmt_fail_image, stmt_final, stmt_forall, stmt_forall_stmt, stmt_form_team, stmt_format, &
        stmt_function, stmt_generic, stmt_guard, stmt_if, stmt_implicit, stmt_import, stmt_inquire, stmt_intent, &
        stmt_interface, stmt_intrinsic, stmt_lock, stmt_module, stmt_namelist, stmt_notify_wait, stmt_open, &
        stmt_optional, stmt_parameter, stmt_pointer, stmt_private, stmt_procedure, stmt_program, stmt_protected, &
        stmt_public, stmt_save, stmt_select, stmt_sequence, stmt_stop, stmt_submodule, stmt_subroutine, stmt_sync_all, &
        stmt_sync_images, stmt_sync_memory, stmt_sync_team, stmt_target, stmt_type, stmt_type_parameter, stmt_unlock, &
        stmt_use, stmt_value, stmt_volatile, stmt_wait, stmt_where
    use flint_statements, only: stmt_allocate, stmt_assign, stmt_backspace, stmt_call, stmt_continue, stmt_cycle, &
        stmt_deallocate, stmt_error_stop, stmt_exit, stmt_flush, stmt_goto, stmt_nullify, stmt_other, stmt_pause, &
        stmt_print, stmt_read, stmt_return, stmt_rewind, stmt_write
    implicit none
    private
    public :: region_list, expression_region, collect_regions

    ! These parser controls never describe an emitted expression. Positive
    ! list selectors are expression roles passed through to individual items.
    integer, parameter :: list_definition = -1, list_case = -2, list_loop = -3

    type expression_region
        type(span) :: tokens
        integer :: role = role_none
        integer :: associate_name=0
        integer :: implied_index=0, data_set=0
    end type
    public :: implied_do_spec
    type region_list
        type(expression_region), allocatable :: items(:)
        type(coshape_spec), allocatable :: coshapes(:)
        integer :: ncoshapes=0
        type(implied_do_spec), allocatable :: loops(:)
        integer :: nloops=0
        integer :: image_control=0, all_images=0
        integer :: count=0
        character(11) :: coverage
    end type
contains
    ! Reuse the result buffer across statements. Coverage describes the
    ! boundaries found, not the validity or meaning of any expression.
    subroutine collect_regions(view,s,item,result,access)
        type(semantic_source), intent(in) :: view
        integer, intent(in) :: s
        type(statement), intent(in) :: item
        type(region_list), intent(inout) :: result
        logical, optional, intent(in) :: access
        logical :: targets
        integer :: first,last,p,q,index_token,depth,set_number
        integer :: kind

        targets=.false.
        index_token=0
        depth=0
        set_number=0
        if (present(access)) targets=access
        first=view%stmt(s)+1
        last=view%stmt(s+1)
        p=item%code
        result%count=0
        result%ncoshapes=0
        result%nloops=0
        result%image_control=0
        result%all_images=0
        result%coverage='complete'
        if (first>last) return
        if (p<first.or.p>last) then
            result%coverage='unsupported'
            return
        end if
        select case(item%kind)
        case (stmt_declaration)
            call declaration_regions()
        case (stmt_data)
            call data_sets()
        case (stmt_equivalence)
            call equivalences()
        case (stmt_implicit)
            block
                type(implicit_spec) :: spec
                if (word(p+1) == 'none') return
                q = p+1
                do while (next_implicit(view, q, last, spec))
                    call prefix(spec%type_spec%first, spec%type_spec%last)
                end do
                if (q /= 0) call incomplete()
            end block
        case (stmt_dimension, stmt_allocatable, stmt_target, stmt_pointer, stmt_codimension, stmt_common)
            block
                type(object_list) :: objects
                type(attribute_object) :: object
                objects = read_objects(view, item, s)
                do while (objects%next(view, object))
                    associate (shape => object%shape, co => object%coshape)
                        if (shape%first /= 0) call bounds(shape%first, shape%last)
                        if (co%first /= 0) call cobounds(co%first, co%last)
                    end associate
                end do
                if (.not. objects%complete()) call incomplete()
            end block
        case (stmt_enumerator, stmt_type_parameter)
            q=separator(p+1,last,'::')
            if (item%kind == stmt_type_parameter .and. word(p+1) == '(') call prefix(p, finish(p+1))
            if (q==0.or.q>last) q=p
            call list(q+1,last,list_definition)
        case (stmt_bind)
            call binding(p)
        case (stmt_parameter)
            if (word(p+1)=='('.and.finish(p+1)==last) then
                call list(p+2,last-1,role_parameter)
            else
                call incomplete()
            end if
        case (stmt_assignment)
            call assignment(p)
        case (stmt_select, stmt_guard, stmt_associate, stmt_if, stmt_where, stmt_branch, stmt_arithmetic_if)
            call control_regions()
        case (stmt_forall, stmt_forall_stmt)
            call concurrent_regions()
        case (stmt_do)
            block
                type(loop_control) :: loop
                loop = read_loop(view,p,last)
                if (.not. loop%complete) call incomplete()
                if (loop%variable /= 0) then
                    if (targets) call add(loop%variable,loop%variable,role_loop_variable)
                    call list(loop%limits%first,last,list_loop)
                else if (loop%condition%first /= 0) then
                    call add(loop%condition%first,loop%condition%last,role_condition)
                else if (loop%concurrent /= 0) then
                    call concurrent_regions()
                end if
            end block
        case (stmt_subroutine, stmt_function, stmt_entry)
            block
                type(header_spec) :: h
                call read_procedure_header(view, item, s, h)
                if (.not. h%complete) call incomplete()
                if (h%result_type%first /= 0) call declaration_type(h%result_type)
                if (h%bind_name%first /= 0) call add(h%bind_name%first, h%bind_name%last, role_bind_name)
            end block
        case (stmt_change, stmt_critical)
            call control(item%kind)
        case (stmt_end_construct)
            if (word(p) == 'endteam' .or. (word(p) == 'end' .and. word(p+1) == 'team')) call control(stmt_end_construct)
            if (word(p)=='endcritical'.or.(word(p)=='end'.and.word(p+1)=='critical')) result%image_control=p
        case (stmt_use, stmt_import, stmt_contains, stmt_empty, stmt_end, stmt_block, stmt_program, stmt_module, &
              stmt_public, stmt_private, stmt_interface, stmt_format, stmt_namelist, stmt_external, stmt_optional, &
              stmt_intent, stmt_save, stmt_intrinsic, stmt_contiguous, stmt_asynchronous, stmt_protected, &
              stmt_volatile, stmt_value, stmt_sequence, stmt_final, stmt_generic, stmt_submodule, stmt_block_data, &
              stmt_end_block_data, stmt_type, stmt_procedure, stmt_enum, stmt_enumeration)
            return
        case default
            kind=item%kind
            if (item%action>0) then
                call control_regions()
                p=item%action
                if (item%action_kind == stmt_assignment) then
                    call assignment(p)
                    return
                end if
                kind = item%action_kind
            end if
            ! Retain recovery for incomplete fragments outside a construct.
            if (kind == stmt_other) then
                if (word(p) == 'else') return
                if (word(p) == 'go') kind = stmt_goto
            end if
            select case(kind)
            case (stmt_sync_all, stmt_sync_memory, stmt_sync_images, stmt_sync_team, stmt_form_team, stmt_lock, &
                  stmt_unlock, stmt_event_post, stmt_event_wait, stmt_notify_wait)
                call control(kind)
                if (result%count==0.and.result%coverage=='partial') result%coverage='unsupported'
                return
            case (stmt_fail_image)
                return
            case (stmt_call)
                call call_regions()
            case (stmt_allocate, stmt_deallocate, stmt_nullify)
                call allocation_regions()
            case (stmt_print, stmt_write, stmt_read, stmt_open, stmt_close, stmt_inquire, stmt_flush, &
                  stmt_wait, stmt_rewind, stmt_backspace, stmt_endfile)
                call io_regions()
            case (stmt_continue, stmt_cycle, stmt_exit)
                return
            case (stmt_pause)
                if (p<last) call add(p+1,last,role_pause_code)
            case (stmt_assign)
                if (last/=p+3.or.word(p+2)/='to') then
                    call incomplete()
                else
                    call labels(p+1,p+1,1)
                    call add(last,last,role_label_variable)
                end if
            case (stmt_return)
                if (p<last) call add(p+1,last,role_return_code)
            case (stmt_stop, stmt_error_stop)
                if (kind == stmt_stop) result%image_control = p
                block
                    type(stop_spec) :: stop
                    stop = read_stop(view,p,last)
                    if (.not. stop%complete) call incomplete()
                    if (stop%code%first /= 0) call add(stop%code%first,stop%code%last,role_stop_code)
                    if (stop%quiet%first /= 0) call add(stop%quiet%first,stop%quiet%last,role_quiet)
                end block
            case (stmt_goto)
                block
                    type(goto_spec) :: jump
                    jump = read_goto(view,p,last)
                    if (.not. jump%complete) call incomplete()
                    if (jump%variable /= 0) call add(jump%variable,jump%variable,role_assigned_label)
                    if (jump%labels%first /= 0) call labels(jump%labels%first,jump%labels%last,0)
                    if (jump%index%first /= 0) call add(jump%index%first,last,role_goto_index)
                end block
            case default
                call incomplete()
            end select
        end select
        if (result%count==0.and.result%coverage=='partial') result%coverage='unsupported'
    contains
        function word(t) result(value)
            integer, intent(in) :: t
            character(keyword_length) :: value
            value=''
            if (t>=first.and.t<=last) value=spelling(view%text,view%lo,view%hi,t)
        end function

        integer function finish(t) result(right)
            integer, intent(in) :: t
            right = closing(view, t, last)
        end function

        subroutine incomplete()
            result%coverage='partial'
        end subroutine

        subroutine labels(a,b,expected)
            integer, intent(in) :: a,b,expected
            integer :: i
            if (a<first.or.b>last.or.b<a.or.mod(b-a,2)/=0) then
                call incomplete()
                return
            end if
            if (expected>0.and.b-a/=2*(expected-1)) call incomplete()
            do i=a,b,2
                if (i>a.and.word(i-1)/=',') call incomplete()
                associate(d=>view%text(view%lo(i)+1:view%hi(i)))
                    if (size(d)>5.or.any(d<'0'.or.d>'9').or.all(d=='0')) call incomplete()
                end associate
            end do
        end subroutine

        subroutine add(a,b,role)
            integer, intent(in) :: a,b
            integer, intent(in) :: role
            type(expression_region), allocatable :: more(:)
            if (a>b) then
                call incomplete()
                return
            end if
            if (.not.allocated(result%items)) allocate(result%items(4))
            if (result%count==size(result%items)) then
                allocate(more(2*result%count))
                more(:result%count)=result%items
                call move_alloc(more,result%items)
            end if
            result%count=result%count+1
            result%items(result%count)=expression_region(span(a,b),role,implied_index=index_token,data_set=set_number)
        end subroutine

        subroutine binding(a)
            integer, intent(in) :: a
            integer :: b
            type(span) :: name
            b=finish(a+1)
            if (.not. language_binding(view, a, b, name)) then
                call incomplete()
            else if (name%first /= 0) then
                call add(name%first, name%last, role_bind_name)
            end if
        end subroutine

        subroutine prefix(a,b)
            integer, intent(in) :: a,b
            integer :: i,r
            i=a
            do while(i<b)
                if (word(i+1)=='(') then
                    r=finish(i+1)
                    if (r==0.or.r>b) then
                        call incomplete()
                        return
                    end if
                    select case(word(i))
                    case ('character', 'integer', 'real', 'complex', 'logical')
                        call intrinsic_selector(i, r)
                    case ('type','class','procedure')
                        if (word(i+3)=='('.and.finish(i+3)==r-1) call list(i+4,r-2,role_type_parameter)
                    case ('classof','typeof')
                        call add(i+2,r-1,role_type_source)
                    case default
                        call list(i+2,r-1,role_type_parameter)
                    end select
                    i=r
                end if
                i=i+1
            end do
        end subroutine

        subroutine intrinsic_selector(first, last)
            integer, intent(in) :: first, last
            type(type_selector) :: params

            params = read_selector(view, first, last)
            if (.not. params%complete) then
                call incomplete()
                return
            end if
            ! KIND can precede LEN. Emit expressions in source order.
            associate (k => params%kind, l => params%length)
                if (k%first > 0 .and. k%first < l%first) call add(k%first, k%last, role_kind)
                if (l%first > 0) then
                    if (word(l%first) /= '*' .and. word(l%first) /= ':') call add(l%first, l%last, role_length)
                end if
                if (k%first > l%first) call add(k%first, k%last, role_kind)
            end associate
        end subroutine intrinsic_selector

        subroutine length_spec(a,b)
            integer, intent(in) :: a,b
            if (word(a)=='('.and.finish(a)==b) then
                if (word(a+1)/='*') call add(a+1,b-1,role_length)
            else
                call add(a,b,role_length)
            end if
        end subroutine

        subroutine declaration_type(spec)
            type(span), intent(in) :: spec
            integer :: a, b

            a = spec%first
            b = spec%last
            if (b <= a) return
            select case (word(a))
            case ('typeof', 'classof')
                call add(a+2, b-1, role_type_source)
            case ('type', 'class', 'procedure')
                if (b > a + 3) call prefix(a, b)
            case ('double')
                if (b > a + 1) call incomplete()
            case default
                if (word(a+1) == '(') then
                    call intrinsic_selector(a, b)
                else if (word(a) == 'character') then
                    call length_spec(a+2, b)
                end if
            end select
        end subroutine declaration_type

        subroutine declaration_regions()
            integer :: i, a
            type(span) :: shape, coshape, length
            associate(d=>item%decl)
                call declaration_type(d%spec)
                do i=1,size(d%attributes)
                    a=d%attributes(i)%first
                    select case (d%attributes(i)%kind)
                    case (attr_dimension)
                        call bounds(a+1, d%attributes(i)%last)
                    case (attr_codimension)
                        call cobounds(a+1,d%attributes(i)%last)
                    case (attr_rank)
                        call add(a+2,d%attributes(i)%last-1,role_rank)
                    case (attr_bind)
                        call binding(a)
                    end select
                end do
                do i=1,size(d%entities)
                    associate(e=>d%entities(i))
                        shape = e%shape()
                        coshape = e%coshape()
                        length = e%length_spec()
                        if (shape%first /= 0) call bounds(shape%first, shape%last)
                        if (coshape%first /= 0) call cobounds(coshape%first, coshape%last)
                        if (length%first /= 0) call length_spec(length%first, length%last)
                        if (e%initialization%first>0) then
                            call add(e%initialization%first+1,e%initialization%last,role_initializer)
                        end if
                    end associate
                end do
            end associate
        end subroutine

        ! J3/24-007 11.1.5-6 and 11.7. Positional operands precede
        ! associations and keyword specifiers, even in a logical IF.
        subroutine control(control_kind)
            integer, intent(in) :: control_kind
            type(image_statement) :: spec
            type(image_operand) :: entry
            if (control_kind /= stmt_notify_wait) result%image_control = p
            spec = read_image(view, control_kind, p, last)
            do while (spec%next(view, entry))
                if (entry%star) then
                    result%all_images = entry%value%first
                    cycle
                end if
                if (entry%coshape%first /= 0) call cobounds(entry%coshape%first, entry%coshape%last)
                call add(entry%value%first, entry%value%last, entry%role)
                if (entry%role == role_team_association) result%items(result%count)%associate_name = entry%tokens%first
            end do
            if (.not. spec%complete()) call incomplete()
        end subroutine

        subroutine cobounds(a,b,allocating)
            integer, intent(in) :: a,b
            logical, optional, intent(in) :: allocating
            type(coshape_spec), allocatable :: more(:)
            integer :: i,n
            if (.not.allocated(result%coshapes)) allocate(result%coshapes(2))
            n=result%ncoshapes
            if (n==size(result%coshapes)) then
                allocate(more(2*n))
                more(:n)=result%coshapes
                call move_alloc(more,result%coshapes)
            end if
            result%ncoshapes=n+1
            associate(c=>result%coshapes(n+1))
                call read_coshape(view,span(a,b),c,allocating)
                if (.not.c%complete) then
                    call incomplete()
                    return
                end if
                if (present(allocating)) then
                    if (allocating) result%image_control=p
                end if
                do i=1,c%corank
                    associate(l=>c%bounds(i)%lower,u=>c%bounds(i)%upper)
                        if (l%first/=0) call add(l%first,l%last,role_lower_cobound)
                        if (u%first/=0) call add(u%first,u%last,role_upper_cobound)
                    end associate
                end do
            end associate
        end subroutine

        subroutine control_regions()
            type(control_header) :: h
            type(selector_spec) :: selector
            integer :: cursor
            h = read_control(view,item%kind,p,last)
            if (.not. h%complete) call incomplete()
            if (h%contents%first == 0) return
            associate (x => h%contents%first, y => h%contents%last)
                select case (h%rule)
                case (1103,1151,1155)
                    cursor = x
                    do while (next_selector(view,cursor,y,selector))
                        if (item%kind == stmt_select .and. cursor /= 0) call incomplete()
                        if (selector%name /= 0) then
                            call add(selector%value%first,selector%value%last,role_association)
                            result%items(result%count)%associate_name = selector%name
                        else if (item%kind == stmt_select) then
                            call add(selector%value%first,selector%value%last,role_select_source)
                        else
                            call incomplete()
                        end if
                    end do
                    if (cursor /= 0) call incomplete()
                case (1143)
                    call add(x,y,role_select_case)
                case (1144)
                    call list(x,y,list_case)
                case (1152)
                    if (word(x) /= '*') call add(x,y,role_rank)
                case (1156)
                    call prefix(x,y)
                case default
                    call add(x,y,role_condition)
                    if (item%kind == stmt_arithmetic_if) call labels(y+2,last,3)
                end select
            end associate
        end subroutine

        subroutine concurrent_regions()
            type(concurrent_header) :: h
            integer :: i
            call read_concurrent(view,s,item,h)
            if (.not.h%complete) then
                call incomplete()
                return
            end if
            if (h%kind_expr%first/=0) call add(h%kind_expr%first,h%kind_expr%last,role_kind)
            do i=1,size(h%controls)
                associate(c=>h%controls(i))
                    call add(c%lower%first,c%lower%last,role_loop_start)
                    call add(c%upper%first,c%upper%last,role_loop_end)
                    if (c%step%first/=0) call add(c%step%first,c%step%last,role_loop_step)
                end associate
            end do
            if (h%mask%first/=0) call add(h%mask%first,h%mask%last,role_mask)
            if (item%action/=0) call assignment(item%action)
        end subroutine

        subroutine assignment(start)
            integer, intent(in) :: start
            type(assignment_spec) :: spec
            spec = read_assignment(view, start, last)
            if (spec%lhs%first == 0) then
                call incomplete()
                return
            end if
            call designator_regions(spec%lhs, merge(role_pointer, role_lhs, spec%pointer))
            call add(spec%rhs%first, last, merge(role_target, role_rhs, targets .and. spec%pointer))
        end subroutine

        subroutine designator_regions(tokens, role)
            type(span), intent(in) :: tokens
            integer, intent(in) :: role
            integer :: t, r
            if (targets) then
                call add(tokens%first, tokens%last, role)
                return
            end if
            t = tokens%first + 1
            do while (t <= tokens%last)
                r = finish(t)
                if (r > t) then
                    if (r > t+1) call list(t+1, r-1, merge(role_cosubscript, role_selector, word(t) == '['))
                    t = r + 1
                else
                    t = t + 1
                end if
            end do
        end subroutine

        subroutine call_regions()
            type(call_spec) :: spec
            type(actual_arg) :: arg
            integer :: cursor
            spec = read_call(view, p, last)
            if (spec%procedure_name == 0) then
                call incomplete()
                return
            end if
            call designator_regions(spec%designator, role_callee)
            cursor = spec%arguments%first
            do while (next_actual(view, cursor, spec%arguments%last, arg))
                if (.not. arg%alternate) call add(arg%value%first, arg%value%last, role_argument)
            end do
            if (cursor /= 0) call incomplete()
        end subroutine

        integer function separator(a,b,x) result(t)
            integer, intent(in) :: a,b
            character(*), intent(in) :: x
            t = find_separator(view, a, b, x)
        end function

        ! Section triplets may omit any endpoint. A double colon can be
        ! one token. Keep the operands neutral (also used for substrings
        ! and pointer bounds) until the designator has been resolved.
        subroutine selector(a,b)
            integer, intent(in) :: a,b
            integer :: t,r
            t=a
            if (word(t)=='@') t=t+1
            if (t>b) call incomplete()
            do while(t<=b)
                r=separator(t,b,':')
                if (r==0) then
                    call incomplete()
                    return
                end if
                if (r>t) call add(t,r-1,role_selector)
                t=r+1
            end do
        end subroutine

        subroutine allocation_regions()
            type(allocation_list) :: objects
            type(allocation_item) :: entry
            objects = read_allocation(view, kind, p, last)
            if (objects%type_spec%first /= 0) call prefix(objects%type_spec%first, objects%type_spec%last)
            do while (objects%next(view, entry))
                call add(entry%value%first, entry%value%last, entry%role)
                if (entry%shape%first /= 0) call bounds(entry%shape%first, entry%shape%last, allocation=.true.)
                if (entry%coshape%first /= 0) call cobounds(entry%coshape%first, entry%coshape%last, .true.)
            end do
            if (.not. objects%complete()) call incomplete()
        end subroutine

        subroutine io_regions()
            type(io_statement) :: io
            type(io_control) :: entry
            io = read_io(view, kind, p, last)
            do while (io%next(view, entry))
                if (entry%expression) call add(entry%value%first, entry%value%last, entry%role)
            end do
            if (.not. io%complete()) call incomplete()
            if (io%items%first /= 0) call list(io%items%first, io%items%last, io%transfer)
        end subroutine

        subroutine bounds(first, last, allocation)
            integer, intent(in) :: first, last
            logical, optional, intent(in) :: allocation
            type(array_spec) :: spec
            integer :: i

            call read_array_spec(view, span(first, last), spec, allocation=allocation)
            if (.not. spec%complete) then
                call incomplete()
                return
            end if
            do i = 1, size(spec%dims)
                associate (d => spec%dims(i))
                    if (d%lower%first /= 0) call add(d%lower%first, d%lower%last, role_lower_bound)
                    if (d%upper%first /= 0) call add(d%upper%first, d%upper%last, role_upper_bound)
                end associate
            end do
        end subroutine bounds

        subroutine equivalences()
            type(span) :: group
            type(equivalence_object) :: entry
            integer :: cursor, t, n, count
            cursor = p+1
            do while (next_equivalence(view, cursor, last, group))
                t = group%first+1
                count = 0
                do while (next_storage_object(view, t, group%last-1, entry))
                    count = count+1
                    do n = 1, entry%count
                        call list(entry%selectors(n)%first, entry%selectors(n)%last, role_selector)
                    end do
                end do
                if (t /= 0 .or. count < 2) call incomplete()
            end do
            if (cursor /= 0) call incomplete()
        end subroutine

        subroutine data_sets()
            type(data_set) :: group
            type(data_constant) :: constant
            integer :: cursor, t
            cursor = p+1
            do while (next_set(view, cursor, last, group))
                set_number = set_number+1
                call list(group%objects%first, group%objects%last, role_data_object)
                t = group%values%first
                do while (next_constant(view, t, group%values%last, constant))
                    associate (repeat => constant%repeat, value => constant%value)
                        if (repeat%first /= 0) call add(repeat%first, repeat%last, role_data_repeat)
                        call add(value%first, value%last, role_data_value)
                    end associate
                end do
                if (t /= 0) call incomplete()
            end do
            if (cursor /= 0) call incomplete()
        end subroutine

        recursive subroutine object(a,b,role)
            integer, intent(in) :: a,b,role
            logical :: complete
            type(implied_do_spec) :: loop
            type(implied_do_spec), allocatable :: more(:)
            call read_implied_do(view,span(a,b),role == role_data_object,loop,complete)
            if (.not. complete) then
                call incomplete()
                return
            end if
            if (loop%variable == 0) then
                call add(a,b,role)
                return
            end if
            if (depth >= 64) then
                call incomplete()
                return
            end if
            if (.not. allocated(result%loops)) allocate(result%loops(4))
            if (result%nloops == size(result%loops)) then
                allocate(more(2*result%nloops))
                more(:result%nloops) = result%loops
                call move_alloc(more,result%loops)
            end if
            loop%parent = index_token
            result%nloops = result%nloops+1
            result%loops(result%nloops) = loop
            index_token = loop%variable
            depth = depth+1
            call list(loop%objects%first,loop%objects%last,role)
            if (loop%integer_spec%first /= 0) call prefix(loop%integer_spec%first,loop%integer_spec%last)
            call add(loop%variable,loop%variable,role_loop_variable)
            call list(loop%variable+2,b-1,list_loop)
            depth = depth-1
            index_token = loop%parent
        end subroutine

        recursive subroutine list(a,b,role)
            integer, intent(in) :: a,b
            integer, intent(in) :: role
            integer :: left,right,colon,n,value
            integer, parameter :: limits(3) = [role_loop_start, role_loop_end, role_loop_step]
            left=a
            n=0
            do
                right=separator(left,b,',')-1
                if (right<left) then
                    call incomplete()
                    return
                end if
                n=n+1
                select case(role)
                case (list_definition)
                    if (word(left+1)=='=') then
                        call add(left+2,right,role_initializer)
                    else if (left/=right) then
                        call incomplete()
                    end if
                case (list_case)
                    colon=separator(left,right,':')
                    if (colon>right) then
                        call add(left,right,role_case_value)
                    else if (colon>0) then
                        if (colon>left) call add(left,colon-1,role_case_lower)
                        if (colon<right) call add(colon+1,right,role_case_upper)
                    else
                        call incomplete()
                    end if
                case (role_selector)
                    call selector(left,right)
                case (role_cosubscript)
                    if (word(left+1)=='=') then
                        if (n==1) call incomplete()
                        select case(word(left))
                        case ('stat')
                            call add(left+2,right,role_stat)
                        case ('team')
                            call add(left+2,right,role_team)
                        case ('team_number')
                            call add(left+2,right,role_team_number)
                        case ('notify')
                            call add(left+2,right,role_notify)
                        case default
                            call incomplete()
                        end select
                    else
                        call add(left,right,role)
                    end if
                case (role_type_parameter)
                    value=left
                    if (left<right.and.word(left+1)=='=') value=left+2
                    if (word(value)=='character'.and.word(value+1)=='('.and.word(right-1)==':') then
                        ! Nonstandard container type arguments in LFortran.
                        call incomplete()
                    else if (word(value)/='*'.and.word(value)/=':') then
                        call add(value,right,role)
                    end if
                case (role_parameter)
                    if (left < right .and. word(left+1) == '=') then
                        call add(left+2, right, role)
                    else
                        call incomplete()
                    end if
                case (list_loop)
                    if (n>3) then
                        call incomplete()
                        return
                    end if
                    call add(left,right,limits(n))
                case (role_output, role_input, role_data_object)
                    call object(left,right,role)
                case default
                    error stop 'expression_regions: unknown list selector'
                end select
                if (right==b) exit
                left=right+2
            end do
            if (role == list_loop.and.n<2) call incomplete()
        end subroutine
    end subroutine

end module expression_regions
