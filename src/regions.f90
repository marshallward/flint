! Top-level expression slots in a classified statement. All indices refer
! to the same semantic view as the statement, never to physical lexemes.
module expression_regions
    use declarations, only: span, spelling, keyword_length, group_end
    use declarations, only: attr_dimension, attr_codimension, attr_rank, attr_bind
    use syntax, only: statement
    use expansion, only: semantic_source
    use concurrent_syntax, only: concurrent_header, read_concurrent
    use coarray_syntax, only: coshape_spec, read_coshape
    use array_specs, only: array_spec, read_array_spec
    use type_selectors, only: type_selector, read_selector
    use procedure_headers, only: header_spec, read_procedure_header, language_binding
    use flint_roles, only: role_access, role_acquired_lock, role_action, role_advance, role_allocate, role_argument, &
        role_assigned_label, role_association, role_asynchronous, role_bind_name, role_blank, role_callee, &
        role_case_lower, role_case_upper, role_case_value, role_condition, role_convert, role_cosubscript, &
        role_data_object, role_data_repeat, role_data_value, role_deallocate, role_decimal, role_delim, role_direct, &
        role_encoding, role_errmsg, role_event_variable, role_exist, role_file, role_fmt, role_form, &
        role_format, role_formatted, role_goto_index, role_id, role_image_set, role_initializer, role_input, &
        role_inquiry_result, role_iolength, role_iomsg, role_iostat, role_kind, role_label_variable, role_leading_zero, &
        role_length, role_lhs, role_lock_variable, role_loop_end, role_loop_start, role_loop_step, role_loop_variable, &
        role_lower_bound, role_lower_cobound, role_mask, role_mold, role_name, role_named, role_new_index, &
        role_newunit, role_nextrec, role_none, role_notify, role_notify_variable, role_nullify, role_number, &
        role_opened, role_output, role_pad, role_parameter, role_pause_code, role_pending, role_pointer, role_pos, &
        role_position, role_quiet, role_rank, role_read, role_readwrite, role_rec, role_recl, role_return_code, &
        role_rhs, role_round, role_select_case, role_select_source, role_selector, role_sequential, role_sign, &
        role_size, role_source, role_stat, role_status, role_stop_code, role_stream, role_target, role_team, &
        role_team_association, role_team_number, role_team_variable, role_type_parameter, role_type_source, &
        role_unformatted, role_unit, role_until_count, role_upper_bound, role_upper_cobound, role_wait_id, role_write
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
    integer, parameter :: list_implicit = -1, list_equivalence = -2, list_storage_object = -3
    integer, parameter :: list_attribute = -4, list_definition = -5, list_codimension = -6
    integer, parameter :: list_case = -7, list_io = -8, list_loop = -9

    type expression_region
        type(span) :: tokens
        integer :: role = role_none
        integer :: associate_name=0
        integer :: implied_index=0, data_set=0
    end type
    type, public :: implied_do_spec
        type(span) :: tokens,integer_spec,objects
        integer :: variable=0,parent=0
    end type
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
        case (stmt_common)
            call common_blocks()
        case (stmt_equivalence)
            call list(p+1,last,list_equivalence)
        case (stmt_implicit)
            if (word(p+1)/='none') call list(p+1,last,list_implicit)
        case (stmt_dimension, stmt_allocatable, stmt_target, stmt_pointer)
            q=p+1
            if (word(q)=='::') q=q+1
            call list(q,last,list_attribute)
        case (stmt_enumerator, stmt_type_parameter)
            q=separator(p+1,last,'::')
            if (item%kind == stmt_type_parameter .and. word(p+1) == '(') call prefix(p, finish(p+1))
            if (q==0.or.q>last) q=p
            call list(q+1,last,list_definition)
        case (stmt_bind)
            call binding(p)
        case (stmt_codimension)
            q=p+1
            if (word(q)=='::') q=q+1
            call list(q,last,list_codimension)
        case (stmt_parameter)
            if (word(p+1)=='('.and.finish(p+1)==last) then
                call list(p+2,last-1,role_parameter)
            else
                call incomplete()
            end if
        case (stmt_assignment)
            call assignment(p)
        case (stmt_select)
            q=p+1
            if (word(p)=='select') q=q+1
            if (word(q)=='('.and.finish(q)==last.and.(word(p)=='selectcase'.or.word(p+1)=='case')) then
                call add(q+1,last-1,role_select_case)
            else if (word(q)=='('.and.finish(q)==last) then
                if (word(q+2)=='=>') then
                    call list(q+1,last-1,role_association)
                else
                    call add(q+1,last-1,role_select_source)
                end if
            else
                call incomplete()
            end if
        case (stmt_guard)
            if (word(p)=='case'.and.word(p+1)=='(') then
                call list(p+2,finish(p+1)-1,list_case)
            else if (word(p)=='rank'.and.word(p+1)=='(') then
                if (word(p+2)/='*') call add(p+2,finish(p+1)-1,role_rank)
            else if ((word(p)=='type'.or.word(p)=='class').and.word(p+1)=='is') then
                q=finish(p+2)
                if (q==0) call incomplete()
                if (q>p+3) call prefix(p+3,q-1)
            else if (word(p+1)/='default') then
                call incomplete()
            end if
        case (stmt_associate)
            if (word(p+1)=='('.and.finish(p+1)==last) then
                call list(p+2,last-1,role_association)
            else
                call incomplete()
            end if
        case (stmt_if, stmt_where)
            call condition(p+1)
        case (stmt_arithmetic_if)
            call condition(p+1)
            call labels(finish(p+1)+1,last,3)
        case (stmt_forall, stmt_forall_stmt)
            call concurrent_regions()
        case (stmt_branch)
            q=p+1
            if (word(q)=='if'.or.word(q)=='where') q=q+1
            if (word(q)=='(') call condition(q)
        case (stmt_do)
            q=p+1
            if (q<=last) then
                associate(label=>view%text(view%lo(q)+1:view%hi(q)))
                    if (all(label>='0'.and.label<='9')) q=q+1
                end associate
            end if
            if (word(q)==',') q=q+1
            if (q>last) return
            if (word(q+1)=='=') then
                if (targets) call add(q,q,role_loop_variable)
                call list(q+2,last,list_loop)
            else if (word(q)=='while') then
                call condition(q+1)
            else if (word(q)=='concurrent') then
                call concurrent_regions()
            else
                call incomplete()
            end if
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
                call condition(p+1)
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
                call actuals(p+1)
            case (stmt_allocate, stmt_deallocate)
                if (word(p+1)=='('.and.finish(p+1)==last) then
                    q=p+2
                    if (kind == stmt_allocate) then
                        q=separator(q,last-1,'::')
                        if (q==last) then
                            q=p+2
                        else if (q>0) then
                            call prefix(p+2,q-1)
                            q=q+1
                        end if
                    end if
                    if (q > 0) call list(q, last-1, merge(role_allocate, role_deallocate, kind == stmt_allocate))
                    if (q==0) call incomplete()
                else
                    call incomplete()
                end if
            case (stmt_print)
                call formatted(role_output)
            case (stmt_write, stmt_read)
                q=finish(p+1)
                if (q>0) then
                    call list(p+2,q-1,list_io)
                else if (kind == stmt_read) then
                    call formatted(role_input)
                else
                    call incomplete()
                end if
                if (q > 0 .and. q < last) call list(q+1, last, merge(role_output, role_input, kind == stmt_write))
            case (stmt_open, stmt_close, stmt_inquire, stmt_flush, stmt_wait, stmt_rewind, stmt_backspace, stmt_endfile)
                q=p+1
                if (word(p)=='end'.and.word(q)=='file') q=q+1
                if (word(q)=='(') then
                    q=finish(q)
                    if (q==0) then
                        call incomplete()
                    else
                        call list(p+2+merge(1,0,word(p)=='end'),q-1,list_io)
                        if (q<last) then
                            if (kind /= stmt_inquire .or. word(p+2) /= 'iolength') call incomplete()
                            call list(q+1,last,role_output)
                        end if
                    end if
                else if (kind == stmt_open .or. kind == stmt_close .or. kind == stmt_inquire .or. kind == stmt_wait) then
                    call incomplete()
                else
                    call add(q,last,role_unit)
                end if
            case (stmt_nullify)
                if (finish(p+1)/=last) call incomplete()
                if (finish(p+1)==last) call list(p+2,last-1,role_nullify)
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
                q=p+1
                if (word(p)=='error') q=q+1
                call stop_regions(q)
            case (stmt_goto)
                q=p+1
                if (word(p)=='go'.and.word(q)=='to') q=q+1
                if (word(q)=='(') then
                    call labels(q+1,finish(q)-1,0)
                    q=finish(q)
                    if (q==0) then
                        call incomplete()
                    else
                        q=q+1
                        if (word(q)==',') q=q+1
                        call add(q,last,role_goto_index)
                    end if
                else if (q>last) then
                    call incomplete()
                else if (view%hash(q)/=0) then
                    call add(q,q,role_assigned_label)
                    if (q<last) then
                        q=q+1
                        if (word(q)==',') q=q+1
                        if (finish(q)/=last) call incomplete()
                        call labels(q+1,last-1,0)
                    end if
                else
                    call labels(q,last,1)
                end if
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
            right=0
            select case(word(t))
            case ('(','[','(/')
                right=group_end(view%text,view%lo,view%hi,t,last)
            end select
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
            integer :: role
            integer :: t,r,left,right,required,n,flags,bit,arrow
            logical :: named_end
            if (control_kind /= stmt_notify_wait) result%image_control = p
            t=p+1
            select case(word(p))
            case ('sync','event','notify','change','form','end')
                t=t+1
            end select
            named_end = control_kind == stmt_end_construct
            required=1
            select case(control_kind)
            case (stmt_sync_all, stmt_sync_memory, stmt_critical, stmt_end_construct)
                required=0
                if (t>last) return
                if (named_end.and.t==last) then
                    if (view%hash(t)/=0) return
                end if
            case (stmt_form_team)
                required=2
            end select
            r=finish(t)
            if (word(t)/='('.or.r==0) then
                call incomplete()
                return
            end if
            if (r/=last) then
                if (.not.named_end.or.r/=last-1.or.view%hash(last)==0) call incomplete()
            end if
            n=0
            flags=0
            left=t+1
            do while(left<r)
                right=separator(left,r-1,',')-1
                if (right<left) then
                    call incomplete()
                    return
                end if
                n=n+1
                if (n<=required) then
                    if (word(left+1)=='='.or.word(left+1)=='=>') then
                        call incomplete()
                        return
                    end if
                    select case(control_kind)
                    case (stmt_sync_images)
                        role = role_image_set
                    case (stmt_change, stmt_sync_team)
                        role = role_team
                    case (stmt_form_team)
                        role=merge(role_team_number, role_team_variable, n==1)
                    case (stmt_lock, stmt_unlock)
                        role = role_lock_variable
                    case (stmt_event_post, stmt_event_wait)
                        role = role_event_variable
                    case (stmt_notify_wait)
                        role = role_notify_variable
                    end select
                    if (word(left)=='*') then
                        if (control_kind /= stmt_sync_images .or. right /= left) then
                            call incomplete()
                            return
                        end if
                        result%all_images=left
                    else
                        call add(left,right,role)
                    end if
                else if (control_kind == stmt_change .and. word(left+1) == '[' .and. flags == 0) then
                    arrow=finish(left+1)+1
                    if (view%hash(left)==0.or.arrow>=right.or.word(arrow)/='=>') then
                        call incomplete()
                        return
                    end if
                    call cobounds(left+1,arrow-1)
                    call add(arrow+1,right,role_team_association)
                    result%items(result%count)%associate_name=left
                else
                    bit=0
                    select case(word(left))
                    case ('stat')
                        role = role_stat
                        bit=1
                    case ('errmsg')
                        role = role_errmsg
                        bit=2
                    case ('acquired_lock')
                        role = role_acquired_lock
                        if (control_kind == stmt_lock) bit = 4
                    case ('until_count')
                        role = role_until_count
                        if (control_kind == stmt_event_wait .or. control_kind == stmt_notify_wait) bit = 4
                    case ('new_index')
                        role = role_new_index
                        if (control_kind == stmt_form_team) bit = 4
                    end select
                    if (bit==0.or.iand(flags,bit)/=0.or.word(left+1)/='='.or.left+2>right) then
                        call incomplete()
                        return
                    end if
                    flags=ior(flags,bit)
                    call add(left+2,right,role)
                end if
                left=right+2
                if (left==r) call incomplete()
            end do
            if (n<required) call incomplete()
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

        subroutine stop_regions(start)
            integer, intent(in) :: start
            integer :: comma
            comma=separator(start,last,',')
            if (comma>start) call add(start,comma-1,role_stop_code)
            if (comma>last) return
            if (comma==0.or.word(comma+1)/='quiet'.or.word(comma+2)/='=') then
                call incomplete()
            else
                call add(comma+3,last,role_quiet)
            end if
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

        subroutine condition(opening)
            integer, intent(in) :: opening
            call add(opening+1,finish(opening)-1,role_condition)
        end subroutine

        subroutine assignment(start)
            integer, intent(in) :: start
            integer :: t,r
            t=start+1
            do while(t<=last)
                select case(word(t))
                case ('=','=>')
                    if (targets) then
                        call add(start,t-1,merge(role_pointer, role_lhs, word(t)=='=>'))
                    end if
                    if (targets.and.word(t)=='=>') then
                        call add(t+1,last,role_target)
                    else
                        call add(t+1,last,role_rhs)
                    end if
                    return
                case ('(','[')
                    r=finish(t)
                    if (r==0) exit
                    if (word(t)=='[') then
                        if (.not.targets) call list(t+1,r-1,role_cosubscript)
                    else if (r>t+1.and..not.targets) then
                        call list(t+1,r-1,role_selector)
                    end if
                    t=r+1
                case ('%')
                    t=t+2
                case default
                    exit
                end select
            end do
            call incomplete()
        end subroutine

        subroutine actuals(start)
            integer, intent(in) :: start
            integer :: t,r
            t=start
            do while(t<=last)
                if (view%hash(t)==0) exit
                t=t+1
                if (t>last) then
                    if (targets) call add(start,t-1,role_callee)
                    return
                end if
                if (word(t)=='(') then
                    r=finish(t)
                    if (r==last) then
                        if (targets) call add(start,t-1,role_callee)
                        if (r>t+1) call list(t+1,r-1,role_argument)
                        return
                    end if
                    if (r==0) exit
                    if (.not.targets) call list(t+1,r-1,role_selector)
                    t=r+1
                end if
                if (word(t)=='[') then
                    r=finish(t)
                    if (r==0) exit
                    if (.not.targets) call list(t+1,r-1,role_cosubscript)
                    t=r+1
                end if
                if (word(t)/='%') exit
                t=t+1
            end do
            call incomplete()
        end subroutine

        ! Return b+1 if absent, zero on an unbalanced group. Never split
        ! inside a nested call, array constructor or character literal.
        integer function separator(a,b,x) result(t)
            integer, intent(in) :: a,b
            character(*), intent(in) :: x
            character(keyword_length) :: w
            t=a
            do while(t<=b)
                w=word(t)
                if (w==x.or.(x==':'.and.w=='::')) return
                select case(w)
                case ('(','[','(/')
                    t=group_end(view%text,view%lo,view%hi,t,b)
                    if (t==0) return
                case (')',']','/)')
                    t=0
                    return
                end select
                t=t+1
            end do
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

        ! Only the last group of an allocate-object supplies its shape.
        ! Earlier groups select components, e.g. pool(i)%data(lo:n).
        subroutine allocation(a,b,role)
            integer, intent(in) :: a,b
            integer, intent(in) :: role
            integer :: t,r
            if (word(a+1)=='=') then
                select case(word(a))
                case ('stat')
                    call add(a+2,b,role_stat)
                case ('errmsg')
                    call add(a+2,b,role_errmsg)
                case ('source')
                    call add(a+2,b,role_source)
                case ('mold')
                    call add(a+2,b,role_mold)
                case default
                    call incomplete()
                end select
                return
            end if
            t=a+1
            do while(t<=b)
                select case(word(t))
                case ('%')
                    t=t+2
                case ('(')
                    r=finish(t)
                    if (r==0.or.r>b) exit
                    if ((r==b.or.word(r+1)=='[').and.role == role_allocate) then
                        call add(a,t-1,role)
                        call bounds(t, r, allocation=.true.)
                        if (r<b) call cobounds(r+1,b,.true.)
                        return
                    end if
                    t=r+1
                case ('[')
                    if (role /= role_allocate) exit
                    call add(a,t-1,role)
                    call cobounds(t,b,.true.)
                    return
                case default
                    exit
                end select
            end do
            if (t==b+1) then
                call add(a,b,role)
            else
                call incomplete()
            end if
        end subroutine

        subroutine formatted(role)
            integer, intent(in) :: role
            integer :: comma
            comma=separator(p+1,last,',')
            if (word(p+1)/='*') call add(p+1,comma-1,role_format)
            if (comma>0.and.comma<=last) call list(comma+1,last,role)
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

        subroutine common_blocks()
            integer :: t,r
            t=p+1
            do
                if (word(t)=='//') then
                    t=t+1
                else if (word(t)=='/') then
                    t=t+1
                    if (word(t)/='/') t=t+1
                    if (word(t)/='/') then
                        call incomplete()
                        return
                    end if
                    t=t+1
                end if
                if (t>last) exit
                if (view%hash(t)==0) exit
                t=t+1
                if (word(t)=='(') then
                    r=finish(t)
                    if (r==0) exit
                    call bounds(t, r)
                    t=r+1
                end if
                if (t>last) return
                if (word(t)/=','.and.word(t)/='/'.and.word(t)/='//') exit
                if (word(t)==',') t=t+1
            end do
            call incomplete()
        end subroutine

        subroutine data_sets()
            integer :: a,opening,closing
            a=p+1
            do
                opening=separator(a,last,'/')
                if (opening<=a.or.opening>=last) then
                    call incomplete()
                    return
                end if
                closing=separator(opening+1,last,'/')
                if (closing<=opening+1.or.closing>last) then
                    call incomplete()
                    return
                end if
                set_number=set_number+1
                call list(a,opening-1,role_data_object)
                call list(opening+1,closing-1,role_data_value)
                if (closing==last) return
                a=closing+1
                if (word(a)==',') a=a+1
            end do
        end subroutine

        ! The control follows the objects. Find its equals at this level
        ! only: a keyword actual or a nested implied DO has its own group.
        recursive subroutine object(a,b,role)
            integer, intent(in) :: a,b
            integer, intent(in) :: role
            integer :: eq,comma,next,outer,id
            type(implied_do_spec), allocatable :: more(:)
            if (word(a)=='('.and.finish(a)==b) then
                eq=separator(a+1,b-1,'=')
                if (eq<b) then
                    if (depth>=64.or.eq<a+4.or.eq>=b-1) then
                        call incomplete()
                        return
                    end if
                    comma=a
                    do
                        next=separator(comma+1,eq-1,',')
                        if (next==0.or.next>=eq) exit
                        comma=next
                    end do
                    if (comma<=a+1.or.view%hash(eq-1)==0) then
                        call incomplete()
                        return
                    end if
                    if (comma/=eq-2) then
                        if (role /= role_data_object.or.word(comma+1)/='integer'.or.word(eq-2)/='::') then
                            call incomplete()
                            return
                        end if
                        if (comma+4/=eq.and.finish(comma+2)/=eq-3) call incomplete()
                    end if
                    if (.not.allocated(result%loops)) allocate(result%loops(4))
                    if (result%nloops==size(result%loops)) then
                        allocate(more(2*result%nloops))
                        more(:result%nloops)=result%loops
                        call move_alloc(more,result%loops)
                    end if
                    id=result%nloops+1
                    result%nloops=id
                    result%loops(id)=implied_do_spec(tokens=span(a,b),objects=span(a+1,comma-1),variable=eq-1,parent=index_token)
                    if (comma/=eq-2) result%loops(id)%integer_spec=span(comma+1,eq-3)
                    outer=index_token
                    index_token=eq-1
                    depth=depth+1
                    call list(a+1,comma-1,role)
                    if (comma/=eq-2) call prefix(comma+1,eq-3)
                    call add(eq-1,eq-1,role_loop_variable)
                    call list(eq+1,b-1,list_loop)
                    depth=depth-1
                    index_token=outer
                    return
                end if
            end if
            call add(a,b,role)
        end subroutine

        ! Decode source keywords once. INQUIRE returns values through most
        ! of its specifiers, while the same words on other statements supply
        ! inputs. Keep the positional FORMAT and keyword FMT labels distinct.
        subroutine io_control(left, right, position)
            integer, intent(in) :: left, right, position
            integer :: value, specifier

            if (word(left+1) /= '=') then
                if (position > 2) then
                    call incomplete()
                else if (word(left) /= '*') then
                    call add(left, right, merge(role_unit, role_format, position == 1))
                end if
                return
            end if

            value = left + 2
            select case (word(left))
            case ('err', 'end', 'eor', 'nml')
                return  ! Statement labels and namelist group names.
            case ('unit')
                if (word(value) /= '*') call add(value, right, role_unit)
            case ('fmt')
                if (word(value) /= '*') call add(value, right, role_fmt)
            case ('id')
                call add(value, right, merge(role_wait_id, role_id, kind == stmt_wait .or. kind == stmt_inquire))
            case ('iostat')
                call add(value, right, role_iostat)
            case ('iomsg')
                call add(value, right, role_iomsg)
            case ('newunit')
                call add(value, right, role_newunit)
            case ('iolength')
                call add(value, right, role_iolength)
            case ('file')
                call add(value, right, role_file)
            case default
                specifier = io_specifier(word(left))
                if (specifier == role_none) then
                    call incomplete()
                else if (kind == stmt_inquire) then
                    call add(value, right, role_inquiry_result)
                else
                    call add(value, right, specifier)
                end if
            end select
        end subroutine io_control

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
                case (list_implicit)
                    ! The last group contains letters, even in INTEGER
                    ! (kind=4) (i-n). Only the earlier group is a selector.
                    value=left+1
                    if (word(left)=='double') value=value+1
                    if (word(value)=='*') value=value+2
                    colon=finish(value)
                    if (colon>0.and.colon<right) then
                        call prefix(left,colon)
                        value=colon+1
                    end if
                    if (word(value)/='('.or.finish(value)/=right) call incomplete()
                case (list_equivalence)
                    if (word(left)=='('.and.finish(left)==right) then
                        call list(left+1,right-1,list_storage_object)
                    else
                        call incomplete()
                    end if
                case (list_storage_object)
                    if (view%hash(left)==0) call incomplete()
                    value=left+1
                    do while(value<=right)
                        colon=finish(value)
                        if (word(value)/='('.or.colon<=value.or.colon>right) then
                            call incomplete()
                            exit
                        end if
                        call list(value+1,colon-1,role_selector)
                        value=colon+1
                    end do
                case (list_attribute)
                    if (view%hash(left)==0) call incomplete()
                    value=left+1
                    if (word(value)=='(') then
                        colon=finish(value)
                        if (colon==0.or.colon>right) then
                            call incomplete()
                            return
                        end if
                        call bounds(value, colon)
                        value=colon+1
                    else if (item%kind == stmt_dimension) then
                        call incomplete()
                    end if
                    if (value<=right) then
                        if (word(value)=='[') then
                            call cobounds(value,right)
                        else
                            call incomplete()
                        end if
                    end if
                case (list_definition)
                    if (word(left+1)=='=') then
                        call add(left+2,right,role_initializer)
                    else if (left/=right) then
                        call incomplete()
                    end if
                case (role_data_value)
                    value=separator(left,right,'*')
                    if (value>0.and.value<=right) then
                        call add(left,value-1,role_data_repeat)
                        call add(value+1,right,role)
                    else
                        call add(left,right,role)
                    end if
                case (role_nullify)
                    call add(left,right,role)
                case (role_allocate, role_deallocate)
                    call allocation(left,right,role)
                case (list_codimension)
                    if (view%hash(left)==0.or.word(left+1)/='[') then
                        call incomplete()
                    else
                        call cobounds(left+1,right)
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
                case (list_io)
                    call io_control(left, right, n)
                case (role_association)
                    if (right>=left+2.and.view%hash(left)/=0.and.word(left+1)=='=>') then
                        call add(left+2,right,role)
                        result%items(result%count)%associate_name=left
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
                case (role_parameter, role_argument)
                    if (left<right.and.word(left+1)=='=') then
                        call add(left+2,right,role)
                    else if (role == role_argument.and.word(left)=='*') then
                        call labels(left+1,right,1)
                    else if (role == role_parameter) then
                        call incomplete()
                    else
                        call add(left,right,role)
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

    integer function io_specifier(keyword) result(specifier)
        character(*), intent(in) :: keyword

        select case (keyword)
        case ('size')
            specifier = role_size
        case ('rec')
            specifier = role_rec
        case ('pos')
            specifier = role_pos
        case ('advance')
            specifier = role_advance
        case ('asynchronous')
            specifier = role_asynchronous
        case ('blank')
            specifier = role_blank
        case ('decimal')
            specifier = role_decimal
        case ('delim')
            specifier = role_delim
        case ('pad')
            specifier = role_pad
        case ('round')
            specifier = role_round
        case ('sign')
            specifier = role_sign
        case ('access')
            specifier = role_access
        case ('action')
            specifier = role_action
        case ('encoding')
            specifier = role_encoding
        case ('form')
            specifier = role_form
        case ('position')
            specifier = role_position
        case ('recl')
            specifier = role_recl
        case ('status')
            specifier = role_status
        case ('convert')
            specifier = role_convert
        case ('direct')
            specifier = role_direct
        case ('exist')
            specifier = role_exist
        case ('formatted')
            specifier = role_formatted
        case ('name')
            specifier = role_name
        case ('named')
            specifier = role_named
        case ('nextrec')
            specifier = role_nextrec
        case ('number')
            specifier = role_number
        case ('opened')
            specifier = role_opened
        case ('pending')
            specifier = role_pending
        case ('read')
            specifier = role_read
        case ('readwrite')
            specifier = role_readwrite
        case ('sequential')
            specifier = role_sequential
        case ('stream')
            specifier = role_stream
        case ('unformatted')
            specifier = role_unformatted
        case ('write')
            specifier = role_write
        case ('leading_zero')
            specifier = role_leading_zero
        case default
            specifier = role_none
        end select
    end function io_specifier
end module expression_regions
