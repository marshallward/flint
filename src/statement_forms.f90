! On-demand grammar for specification and control statements. Keep
! original token numbers even for repeated or macro-generated names.
module statement_forms
    use syntax, only: statement
    use expansion, only: semantic_source
    use declarations, only: span, spelling
    use procedure_headers, only: language_binding
    use association_syntax, only: use_spec, use_item, read_use, next_use_item, use_name, use_generic, &
                                 use_rename, use_operator_rename, import_spec, read_import
    use declarations, only: attribute_kind, attr_abstract, attr_extends, attr_public, attr_private, attr_bind, &
                           attr_pass, attr_nopass, attr_deferred, attr_non_overridable, attr_intent, attr_rank
    use scope_syntax, only: construct_link, read_link
    use control_syntax, only: control_header, read_control, selector_spec, next_selector, loop_control, read_loop, &
                             goto_spec, read_goto, stop_spec, read_stop, implied_do_spec, read_implied_do
    use concurrent_syntax, only: concurrent_header, read_concurrent
    use flint_statements, only: stmt_do, stmt_forall_stmt, stmt_select, stmt_associate, stmt_guard, stmt_branch, &
        stmt_if, stmt_if_stmt, stmt_where_stmt, stmt_stop, stmt_error_stop, stmt_return, stmt_goto
    use array_specs, only: array_spec, read_array_spec
    use coarray_syntax, only: coshape_spec, read_coshape
    use token_syntax, only: find_separator => separator, closing, next_field
    use action_syntax, only: call_spec, read_call, actual_arg, next_actual, assignment_spec, read_assignment, &
                             allocation_list, allocation_item, read_allocation
    use flint_statements, only: stmt_call, stmt_deallocate
    use flint_roles, only: role_allocate, role_deallocate, role_nullify
    use io_syntax, only: io_statement, io_control, read_io
    use image_syntax, only: image_statement, image_operand, read_image
    use flint_roles, only: role_label, role_input
    use flint_statements, only: stmt_print, stmt_write, stmt_read, stmt_open, stmt_close, stmt_inquire, stmt_flush, &
        stmt_wait, stmt_rewind, stmt_backspace, stmt_endfile, stmt_change, stmt_critical, stmt_end_construct, &
        stmt_sync_all, stmt_sync_memory, stmt_sync_images, stmt_sync_team, stmt_form_team, stmt_lock, stmt_unlock, &
        stmt_event_post, stmt_event_wait, stmt_notify_wait
    use attribute_objects, only: object_list, attribute_object, read_objects
    use specification_syntax, only: implicit_spec, next_implicit, data_set, next_set, data_constant, next_constant, &
                                    equivalence_object, next_equivalence, next_storage_object
    use flint_statements, only: stmt_common, stmt_data, stmt_equivalence
    use flint_statements, only: stmt_allocatable, stmt_allocate, stmt_assignment, stmt_asynchronous, stmt_bind, &
        stmt_block_data, stmt_codimension, stmt_contains, stmt_contiguous, stmt_continue, stmt_declaration, &
        stmt_dimension, stmt_end, stmt_enum, stmt_enumeration, stmt_enumerator, stmt_external, stmt_fail_image, &
        stmt_final, stmt_forall, stmt_generic, stmt_implicit, stmt_import, stmt_intent, stmt_interface, stmt_intrinsic, &
        stmt_namelist, stmt_nullify, stmt_optional, stmt_pointer, stmt_private, stmt_procedure, stmt_protected, &
        stmt_public, stmt_save, stmt_sequence, stmt_target, stmt_type, stmt_type_parameter, stmt_use, stmt_value, &
        stmt_volatile, stmt_where
    implicit none
    private
    public :: statement_form, syntax_part, read_form
    integer, parameter :: names_only = 0, type_attributes = 1, binding_attributes = 2, definitions = 3, &
        access_ids = 4, letters = 5, object_names = 6, none_specs = 7
    type syntax_part
        character(16) :: role=''
        integer :: rule=0
        type(span) :: tokens,value
    end type
    type statement_form
        integer :: rule=0,count=0
        logical :: complete=.false.
        type(construct_link) :: link
        type(syntax_part), allocatable :: parts(:)
    end type
contains
    subroutine read_form(v,st,s,f)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:)
        integer, intent(in) :: s
        type(statement_form), intent(out) :: f
        integer :: a,b,i,j,k,l,r,t,owner,rule
        integer :: kind
        logical :: in_type,ok,proc
        a=st(s)%code
        b=v%stmt(s+1)
        if (a>b) return
        call read_link(v,st,s,f%link)
        f%rule=f%link%rule
        kind=st(s)%kind
        owner=st(s)%scope
        in_type = st(owner)%kind == stmt_type
        ok=.true.
        i=a+1
        select case(kind)
        case (stmt_type, stmt_enum, stmt_enumeration)
            select case(kind)
            case (stmt_type)
                f%rule=727
            case (stmt_enum)
                f%rule=760
            case (stmt_enumeration)
                f%rule=767
                if (word(a)=='enumeration') then
                    if (word(i)/='type') return
                    i=i+1
                end if
            end select
            if (word(i)==',') then
                j=find(i+1,b,'::')
                if (j > b .and. kind /= stmt_enum) return
                if (kind == stmt_enum .and. (j /= i + 5 .or. word(i+1) /= 'bind')) return
                if (kind == stmt_enumeration .and. j /= i + 2) return
                call list(i+1,j-1,'type_attr',728,type_attributes)
                i=j
            else if (kind == stmt_enum) then
                return
            end if
            if (word(i)=='::') then
                if (i==b) return
                i=i+1
            end if
            if (i<=b) then
                if (.not.name(i)) return
                call add('name',0,i,i)
                if (i<b) then
                    if (kind /= stmt_type .or. ending(i+1) /= b) return
                    call list(i+2,b-1,'type_parameter',0)
                end if
            else if (kind /= stmt_enum) then
                return
            end if
        case (stmt_type_parameter)
            f%rule=732
            j=find(i,b,',')
            if (j>b.or.word(j+2)/='::') return
            if (word(j+1)/='kind'.and.word(j+1)/='len') return
            call add('parameter_attr',734,j+1,j+1)
            call list(j+3,b,'parameter_decl',733,definitions)
        case (stmt_declaration)
            associate(d=>st(s)%decl)
                f%rule=merge(737,801,in_type)
                proc=word(a)=='procedure'
                if (proc) f%rule=merge(741,1512,in_type)
                call add('type_spec',0,d%spec%first,d%spec%last)
                if (word(a)=='procedure'.and.d%spec%last>a+2) call add('proc_interface',1513,a+2,d%spec%last-1)
                rule=merge(738,802,in_type)
                if (proc) rule=merge(742,1514,in_type)
                do j=1,size(d%attributes)
                    associate (attr => d%attributes(j))
                        call attribute(attr%first, attr%last, 'attribute', rule, attr%kind)
                    end associate
                end do
                rule=merge(739,803,in_type)
                if (proc) rule=merge(0,1515,in_type)
                do j=1,size(d%entities)
                    associate(e=>d%entities(j))
                        k=e%tokens%first
                        call add('entity',rule,k,e%tokens%last,k,k)
                        l=e%initialization%first
                        if (l==0) cycle
                        t=merge(743,805,in_type)
                        if (word(a)=='procedure') t=1517
                        call add('initialization',t,l,e%tokens%last,l+1,e%tokens%last)
                        if (word(l)=='=>') then
                            if (word(l+1)=='null'.and.ending(l+2)==e%tokens%last) then
                                call add('null_init',806,l+1,e%tokens%last)
                            else
                                call add('initial_target',merge(1518,744,proc),l+1,e%tokens%last)
                            end if
                        end if
                    end associate
                end do
            end associate
        case (stmt_enumerator)
            f%rule=761
            if (st(st(s)%parent)%kind == stmt_enumeration) f%rule = 768
            if (word(i)=='::') i=i+1
            if (f%rule==761) then
                call list(i,b,'enumerator',762,definitions)
            else
                call list(i,b,'name',0)
            end if
        case (stmt_procedure)
            if (st(s)%opens) then
                f%rule=1542
                if (st(s)%name/=b) return
                call add('name',0,b,b)
            else if (in_type) then
                f%rule=749
                rule=750
                if (word(i)=='(') then
                    if (ending(i)/=i+2.or..not.name(i+1)) return
                    call add('interface',1516,i+1,i+1)
                    i=i+3
                    if (word(i)/=',') return
                    rule=0
                end if
                if (word(i)==',') then
                    j=find(i+1,b,'::')
                    if (j>b) return
                    call list(i+1,j-1,'binding_attr',752,binding_attributes)
                    i=j
                end if
                if (word(i)=='::') i=i+1
                call list(i,b,'binding',rule,definitions)
            else
                f%rule=1506
                if (word(a)=='module') i=i+1
                if (word(i)=='::') i=i+1
                call list(i,b,'specific',1507)
            end if
        case (stmt_generic)
            f%rule=merge(751,1510,in_type)
            if (word(i)==',') then
                if (word(i+1)/='private'.and.word(i+1)/='public') return
                call add('access',807,i+1,i+1)
                i=i+2
            end if
            if (word(i)/='::') return
            j=find(i+1,b,'=>')
            if (j>b) return
            call generic(i+1,j-1)
            call list(j+1,b,'specific',merge(0,1507,in_type))
        case (stmt_interface)
            f%rule=1503
            if (word(a)=='abstract') then
                if (b/=i) return
                call add('abstract',0,a,a)
            else if (i<=b) then
                call generic(i,b)
            end if
        case (stmt_use)
            f%rule=1409
            call use_parts()
        case (stmt_public, stmt_private)
            f%rule=830
            if (in_type .and. kind == stmt_private .and. a == b) then
                f%rule=745
                do j=owner+1,s-1
                    if (st(j)%kind == stmt_contains .and. st(j)%scope == owner) f%rule = 747
                end do
            end if
            if (i<=b) then
                if (word(i)=='::') i=i+1
                call list(i,b,'access_id',831,access_ids)
            end if
        case (stmt_implicit)
            f%rule=866
            if (word(i)=='none') then
                call add('none',0,i,i)
                if (i<b) then
                    if (ending(i+1)/=b) return
                    if (i+2<b) call list(i+2,b-1,'none_spec',869,none_specs)
                end if
            else
                block
                    type(implicit_spec) :: spec
                    do while (next_implicit(v, i, b, spec))
                        associate (t => spec%type_spec, ranges => spec%letters)
                            call add('implicit_spec', 867, t%first, ranges%last+1, t%first, t%last)
                            call list(ranges%first, ranges%last, 'letter', 868, letters)
                        end associate
                    end do
                    if (i /= 0) ok = .false.
                end block
            end if
        case (stmt_data)
            call data_parts()
        case (stmt_equivalence)
            call equivalence_parts()
        case (stmt_import)
            f%rule=870
            block
                type(import_spec) :: spec
                spec = read_import(v, a, b)
                if (spec%mode == 0) return
                if (spec%keyword /= 0) call add('import_mode', 0, spec%keyword, spec%keyword)
                if (spec%names%first /= 0) then
                    do j = spec%names%first, spec%names%last, 2
                        call add('name', 0, j, j)
                    end do
                end if
            end block
        case (stmt_namelist)
            f%rule=871
            do
                if (word(i)/='/'.or..not.name(i+1).or.word(i+2)/='/') return
                call add('group',0,i+1,i+1)
                i=i+3
                j=find(i,b,'/')
                k=j-1
                if (j<=b.and.word(k)==',') k=k-1
                call list(i,k,'member',872)
                if (j>b.or.j<=i) exit
                i=j
            end do
        case (stmt_dimension, stmt_target, stmt_allocatable, stmt_pointer, stmt_codimension, stmt_common)
            call attribute_parts()
        case (stmt_intent, stmt_bind, stmt_external, stmt_intrinsic, stmt_optional, stmt_asynchronous, stmt_contiguous, &
              stmt_protected, stmt_save, stmt_value, stmt_volatile, stmt_final)
            rule=0
            select case(kind)
            case (stmt_intent, stmt_bind)
                f%rule = merge(852, 835, kind == stmt_intent)
                r=ending(i)
                if (r==0) return
                call attribute(a, r, 'attribute', 0, merge(attr_bind, attr_intent, kind == stmt_bind))
                i=r+1
                if (kind == stmt_bind) rule = 836
            case (stmt_external)
                f%rule=1511
            case (stmt_intrinsic)
                f%rule=1519
            case (stmt_optional)
                f%rule=853
            case (stmt_asynchronous)
                f%rule=834
            case (stmt_contiguous)
                f%rule=839
            case (stmt_protected)
                f%rule=858
            case (stmt_save)
                f%rule=859
                rule=860
            case (stmt_value)
                f%rule=864
            case (stmt_volatile)
                f%rule=865
            case (stmt_final)
                f%rule=753
            end select
            if (word(i)=='::') i=i+1
            if (kind /= stmt_save .or. a /= b) call list(i, b, 'object', rule, object_names)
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
                if (stop%code%first /= 0) call add('stop_code',1164,stop%code%first,stop%code%last)
                if (stop%quiet%first /= 0) call add('quiet',0,stop%quiet%first,stop%quiet%last)
            end block
        case (stmt_goto)
            block
                type(goto_spec) :: jump
                jump = read_goto(v,a,b)
                if (jump%variable /= 0) return
                f%rule = merge(1160,1159,jump%index%first /= 0)
                ok = jump%complete
                if (jump%labels%first /= 0) call add('labels',0,jump%labels%first,jump%labels%last)
                if (jump%index%first /= 0) call add('goto_index',0,jump%index%first,b)
            end block
        case (stmt_return)
            f%rule = 1545
            if (a < b) call add('return_code',0,a+1,b)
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
                    call add('pointer_object', 0, a, k)
                    if (spec%bounds%first /= 0) call bounds(k+1, spec%lhs%last, .true.)
                    call add('target', 0, spec%rhs%first, b)
                end if
            end block
            if (st(st(s)%parent)%kind == stmt_where) call add('where_assignment', 1046, a, b)
            if (st(st(s)%parent)%kind == stmt_forall) call add('forall_assign', 1054, a, b)
        case (stmt_sequence, stmt_contains, stmt_continue, stmt_fail_image)
            select case(kind)
            case (stmt_sequence)
                f%rule=731
            case (stmt_contains)
                f%rule=1546
            case (stmt_continue)
                f%rule=1161
            case (stmt_fail_image)
                f%rule=1165
                if (word(a)=='fail') i=i+1
            end select
            if (i/=b+1) return
        case (stmt_block_data)
            f%rule=1421
            if (word(a)=='block') i=i+1
            if (i<=b) then
                if (i/=b.or..not.name(i)) return
                call add('name',0,i,i)
            end if
        case (stmt_end)
            if (f%rule==1504.and.f%link%end_name>0) call generic(f%link%end_name,b)
        end select
        f%complete=ok.and.f%rule/=0
    contains
        function word(n) result(w)
            integer, intent(in) :: n
            character(16) :: w
            w=''
            if (n>=a.and.n<=b) w=spelling(v%text,v%lo,v%hi,n)
        end function
        logical function name(n)
            integer, intent(in) :: n
            name=.false.
            if (n>=a.and.n<=b) name=v%hash(n)/=0
        end function
        integer function ending(n)
            integer, intent(in) :: n
            ending = closing(v, n, b)
        end function
        integer function find(first,last,key) result(n)
            integer, intent(in) :: first,last
            character(*), intent(in) :: key
            n = find_separator(v, first, last, key)
            if (n == 0) then
                ok = .false.
                n = last+1
            end if
        end function
        subroutine add(role,id,first,last,x,y)
            character(*), intent(in) :: role
            integer, intent(in) :: id,first,last
            integer, optional, intent(in) :: x,y
            type(syntax_part), allocatable :: more(:)
            if (first<a.or.last>b.or.last<first) then
                ok=.false.
                return
            end if
            if (.not.allocated(f%parts)) allocate(f%parts(4))
            if (f%count==size(f%parts)) then
                allocate(more(2*f%count))
                more(:f%count)=f%parts
                call move_alloc(more,f%parts)
            end if
            f%count=f%count+1
            f%parts(f%count)=syntax_part(role,id,span(first,last),span())
            if (present(x).and.present(y)) then
                if (x<first.or.y>last.or.x>y) then
                    ok=.false.
                else
                    f%parts(f%count)%value=span(x,y)
                end if
            end if
        end subroutine
        subroutine loop_parts()
            type(loop_control) :: loop
            type(concurrent_header) :: header
            type(span) :: field
            integer :: cursor, count
            if (kind == stmt_do) then
                loop = read_loop(v,a,b)
                f%rule = merge(1121,1122,loop%label /= 0)
                if (loop%label /= 0) call add('label',0,loop%label,loop%label)
                ok = loop%complete
                if (loop%variable /= 0) then
                    call add('do_variable',1124,loop%variable,loop%variable)
                    cursor = loop%limits%first
                    count = 0
                    do while (next_field(v,cursor,b,field))
                        count = count+1
                        call add('limit',0,field%first,field%last)
                    end do
                    if (cursor /= 0 .or. count < 2 .or. count > 3) ok = .false.
                end if
                if (loop%condition%first /= 0) call add('condition',0,loop%condition%first,loop%condition%last)
                if (loop%concurrent == 0) return
            else
                f%rule = merge(1052,1056,kind == stmt_forall)
            end if
            call read_concurrent(v,s,st(s),header)
            ok = header%complete
            if (ok) call add('header',1125,header%tokens%first,header%tokens%last)
            if (kind == stmt_forall_stmt) call add('forall_assign',1054,st(s)%action,b)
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
                                call add('association',1104,selector%name,value%last,value%first,value%last)
                            else
                                call add('selector',1105,value%first,value%last)
                            end if
                        end associate
                    end do
                    if (cursor /= 0) ok = .false.
                case (1143)
                    call add('case_expr',1146,x,y)
                case (1144)
                    cursor = x
                    do while (next_field(v,cursor,y,field))
                        call add('case_range',1148,field%first,field%last)
                    end do
                    if (cursor /= 0) ok = .false.
                case (1152)
                    call add('rank',0,x,y)
                case (1156)
                    call add('type_spec',0,x,y)
                case (1042,1044,1048)
                    call add('mask',1047,x,y)
                case default
                    call add('condition',0,x,y)
                end select
            end associate
            if (st(s)%action > 0) call add('action',merge(1046,0,kind == stmt_where_stmt),st(s)%action,b)
        end subroutine

        recursive subroutine implied_parts(field, data, depth)
            type(span), intent(in) :: field
            logical, intent(in) :: data
            integer, intent(in) :: depth
            type(implied_do_spec) :: loop
            type(span) :: child
            logical :: complete
            integer :: cursor
            call read_implied_do(v,field,data,loop,complete)
            if (.not. complete) ok = .false.
            if (loop%variable == 0) return
            if (depth >= 64) then
                ok = .false.
                return
            end if
            call add('implied_do',merge(843,1218,data),field%first,field%last,loop%variable,loop%variable)
            cursor = loop%objects%first
            do while (next_field(v,cursor,loop%objects%last,child))
                call add('implied_object',merge(844,1219,data),child%first,child%last)
                call implied_parts(child,data,depth+1)
            end do
            if (cursor /= 0) ok = .false.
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
                    call add('io_control', io%control_rule, x%first, x%last, value%first, value%last)
                end associate
            end do
            if (.not. io%complete()) ok = .false.
            cursor = io%items%first
            do while (next_field(v, cursor, io%items%last, field))
                call add(role_label(io%transfer), merge(1216,1217,io%transfer == role_input), field%first, field%last)
                call implied_parts(field,.false.,0)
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
                    call add(role_label(entry%role), entry%rule, x%first, x%last, value%first, value%last)
                end associate
            end do
            if (.not. spec%complete()) ok = .false.
        end subroutine

        subroutine data_parts()
            type(data_set) :: group
            type(data_constant) :: constant
            type(span) :: field
            integer :: cursor, t, start
            f%rule = 840
            cursor = a+1
            do while (next_set(v, cursor, b, group))
                call add('data_set', 841, group%objects%first, group%values%last+1)
                t = group%objects%first
                do while (next_field(v, t, group%objects%last, field))
                    call add('data_object', 842, field%first, field%last)
                    call implied_parts(field,.true.,0)
                end do
                if (t /= 0) ok = .false.
                t = group%values%first
                do while (next_constant(v, t, group%values%last, constant))
                    start = constant%repeat%first
                    if (start == 0) start = constant%value%first
                    call add('data_value', 846, start, constant%value%last, constant%value%first, constant%value%last)
                    if (constant%repeat%first /= 0) call add('data_repeat', 847, start, constant%repeat%last)
                end do
                if (t /= 0) ok = .false.
            end do
            if (cursor /= 0) ok = .false.
        end subroutine

        subroutine equivalence_parts()
            type(span) :: group
            type(equivalence_object) :: object
            integer :: cursor, t, count
            f%rule = 873
            cursor = a+1
            do while (next_equivalence(v, cursor, b, group))
                call add('equivalence_set', 874, group%first, group%last)
                t = group%first+1
                count = 0
                do while (next_storage_object(v, t, group%last-1, object))
                    count = count+1
                    call add('storage_object', 875, object%tokens%first, object%tokens%last)
                end do
                if (t /= 0 .or. count < 2) ok = .false.
            end do
            if (cursor /= 0) ok = .false.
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
            call add('designator', 1522, a+1, spec%designator%last, spec%procedure_name, spec%procedure_name)
            cursor = spec%arguments%first
            do while (next_actual(v, cursor, spec%arguments%last, arg))
                call add('actual_arg', 1523, arg%tokens%first, arg%tokens%last, arg%value%first, arg%value%last)
                if (arg%alternate) call add('alt_return', 1525, arg%value%first, arg%value%last)
            end do
            if (cursor /= 0) ok = .false.
        end subroutine

        subroutine allocation_parts()
            type(allocation_list) :: objects
            type(allocation_item) :: entry
            type(coshape_spec) :: co
            objects = read_allocation(v, kind, a, b)
            f%rule = objects%rule
            if (objects%type_spec%first /= 0) call add('type_spec', 0, objects%type_spec%first, objects%type_spec%last)
            do while (objects%next(v, entry))
                associate (x => entry%tokens%first, y => entry%tokens%last, value => entry%value)
                    select case (entry%role)
                    case (role_allocate)
                        call add('allocation', 933, x, y, value%first, value%last)
                        if (entry%shape%first /= 0) call bounds(entry%shape%first, entry%shape%last, .false.)
                        if (entry%coshape%first /= 0) then
                            call read_coshape(v, entry%coshape, co, allocation=.true.)
                            if (.not. co%complete) ok = .false.
                            call add('allocate_coshape', 940, entry%coshape%first+1, y-1)
                        end if
                    case (role_deallocate)
                        call add('allocate_object', 934, x, y)
                    case (role_nullify)
                        call add('pointer_object', 943, x, y)
                    case default
                        if (kind == stmt_allocate) then
                            call add('alloc_opt', 930, x, y, value%first, y)
                        else
                            call add('dealloc_opt', 945, x, y, value%first, y)
                        end if
                    end select
                end associate
            end do
            if (.not. objects%complete()) ok = .false.
        end subroutine

        subroutine attribute_parts()
            type(object_list) :: objects
            type(attribute_object) :: object
            type(array_spec) :: shape
            type(coshape_spec) :: co
            integer :: last

            objects = read_objects(v, st(s), s)
            f%rule = objects%rule
            do while (objects%next(v, object))
                if (object%block_prefix%first /= 0) call add('common_block', 0, &
                    object%block_prefix%first, object%block_prefix%last)
                last = max(object%name, object%shape%last, object%coshape%last)
                call add('object', objects%object_rule, object%name, last, object%name, object%name)
                if (object%shape%first /= 0) then
                    call read_array_spec(v, object%shape, shape, deferred=kind == stmt_pointer .or. kind == stmt_allocatable)
                    if (.not. shape%complete) ok = .false.
                    if (kind == stmt_pointer .and. shape%rule /= 822) ok = .false.
                    call add('array_spec', 814, object%shape%first+1, object%shape%last-1)
                end if
                if (object%coshape%first /= 0) then
                    call read_coshape(v, object%coshape, co)
                    if (.not. co%complete) ok = .false.
                    call add('coarray_spec', 809, object%coshape%first+1, object%coshape%last-1)
                end if
            end do
            if (.not. objects%complete()) ok = .false.
        end subroutine attribute_parts

        subroutine use_parts()
            type(use_spec) :: spec
            type(use_item) :: item
            integer :: cursor

            spec = read_use(v, a, b)
            if (spec%module_token == 0) then
                ok = .false.
                return
            end if
            if (spec%nature /= 0) call add('nature', 1410, spec%nature, spec%nature)
            call add('module', 0, spec%module_token, spec%module_token)
            if (spec%only /= 0) call add('only', 0, spec%only, spec%only+1)
            cursor = spec%list%first
            do while (next_use_item(v, spec, cursor, item))
                associate (local => item%local, remote => item%remote)
                    select case (item%kind)
                    case (use_name)
                        call add('imported', 1412, local%first, local%last)
                    case (use_generic)
                        call generic(local%first, local%last)
                    case (use_rename, use_operator_rename)
                        call add('rename', 1411, local%first, remote%last, remote%first, remote%last)
                        if (item%kind == use_operator_rename) then
                            call add('local_operator', 1414, local%first+2, local%last-1)
                            call add('use_operator', 1415, remote%first+2, remote%last-1)
                        end if
                    end select
                end associate
            end do
            if (cursor < 0) ok = .false.
        end subroutine use_parts

        subroutine generic(x,y)
            integer, intent(in) :: x,y
            if (.not.name(x)) ok=.false.
            if (x==y) then
                call add('generic',1508,x,y)
                return
            end if
            if (ending(x+1)/=y) ok=.false.
            select case(word(x))
            case ('read','write')
                if (y/=x+3.or.(word(x+2)/='formatted'.and.word(x+2)/='unformatted')) ok=.false.
                call add('defined_io',1509,x,y,x+2,y-1)
            case ('operator','assignment')
                if (word(x)=='assignment'.and.word(x+2)/='=') ok=.false.
                call add('generic',1508,x,y,x+2,y-1)
            case default
                ok=.false.
            end select
        end subroutine
        subroutine attribute(x, y, role, id, attr, context)
            integer, intent(in) :: x, y, id, attr
            integer, optional, intent(in) :: context
            character(*), intent(in) :: role
            integer :: rid, mode
            mode = names_only
            if (present(context)) mode = context
            rid=id
            if (mode == type_attributes) then
                select case (attr)
                case (attr_abstract, attr_extends)
                    if (kind /= stmt_type) ok = .false.
                case (attr_public, attr_private)
                    if (kind == stmt_enum) ok = .false.
                case (attr_bind)
                    if (kind == stmt_enumeration .or. y /= x + 3) ok = .false.
                case default
                    ok=.false.
                end select
            else if (mode == binding_attributes) then
                select case (attr)
                case (attr_public, attr_private, attr_pass, attr_nopass, attr_deferred, attr_non_overridable)
                case default
                    ok=.false.
                end select
            end if
            select case (attr)
            case (attr_public, attr_private)
                rid=807
                if (x/=y) ok=.false.
            case (attr_abstract, attr_nopass, attr_deferred, attr_non_overridable)
                if (x/=y) ok=.false.
            case (attr_bind)
                rid=808
                if (.not. language_binding(v, x, y)) ok = .false.
            case (attr_intent)
                rid=828
                select case(word(x+2))
                case ('in','out','inout')
                    if (y/=x+3.and..not.(y==x+4.and.word(x+2)=='in'.and.word(x+3)=='out')) ok=.false.
                case default
                    ok=.false.
                end select
            case (attr_rank)
                rid=829
            case (attr_extends, attr_pass)
                if (y>x.and.(y/=x+3.or..not.name(x+2))) ok=.false.
                if (attr == attr_extends .and. x == y) ok = .false.
            end select
            if (.not.name(x)) ok=.false.
            if (y>x) then
                if (ending(x+1)/=y) ok=.false.
                call add(role,rid,x,y,x+2,y-1)
            else
                call add(role,rid,x,y)
            end if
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
                        call add('pointer_bound',d%rule,d%lower%first,z,d%lower%first,d%lower%last)
                    else if (d%lower%first/=0) then
                        call add('lower_bound',merge(937,936,spec%vector_rule/=0),d%lower%first,d%lower%last)
                    end if
                    if (d%upper%first/=0) call add('upper_bound',merge(939,938,spec%vector_rule/=0), &
                        d%upper%first,d%upper%last)
                end associate
            end do
        end subroutine
        subroutine list(first,last,role,id,context)
            integer, intent(in) :: first,last,id
            integer, optional, intent(in) :: context
            character(*), intent(in) :: role
            type(span) :: field
            integer :: x,y,cursor,mode
            mode = names_only
            if (present(context)) mode = context
            cursor = first
            do while (next_field(v,cursor,last,field))
                x = field%first
                y = field%last
                select case(mode)
                case (type_attributes,binding_attributes)
                    call attribute(x, y, role, id, attribute_kind(word(x)), mode)
                case (definitions)
                    if (.not.name(x)) ok=.false.
                    if (y>x) then
                        if (id==0) ok=.false.
                        if (id==750) then
                            if (word(x+1)/='=>'.or.y/=x+2.or..not.name(y).or.word(first-1)/='::') ok=.false.
                        else if (word(x+1)/='=') then
                            ok=.false.
                        end if
                        call add(role,id,x,y,x+2,y)
                    else
                        call add(role,id,x,y)
                    end if
                case (access_ids)
                    if (x<y) then
                        call generic(x,y)
                    else
                        if (.not.name(x)) ok=.false.
                        call add(role,id,x,y)
                    end if
                case (letters)
                    if (x/=y.and.(x+2/=y.or.word(x+1)/='-')) ok=.false.
                    if (.not.name(x).or..not.name(y).or.len_trim(word(x))/=1.or.len_trim(word(y))/=1) ok=.false.
                    call add(role,id,x,y)
                case (object_names)
                    if (word(x)=='/'.and.(id==860.or.id==836)) then
                        if (y/=x+2.or.word(y)/='/'.or..not.name(x+1)) ok=.false.
                        call add('common_block',id,x,y,x+1,x+1)
                    else
                        if (.not.name(x)) ok=.false.
                        if (x /= y) ok = .false.
                        call add(role,id,x,y,x,x)
                    end if
                case default
                    if (.not.name(x).or.x/=y) ok=.false.
                    if (mode == none_specs .and. word(x)/='external'.and.word(x)/='type') ok=.false.
                    call add(role,id,x,y)
                end select
            end do
            if (cursor /= 0) ok = .false.
        end subroutine
    end subroutine
end module
