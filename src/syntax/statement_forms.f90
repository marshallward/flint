! On-demand grammar for specification and control statements. Keep
! original token numbers even for repeated or macro-generated names.
module statement_forms
    use syntax, only: statement
    use semantic_views, only: semantic_source
    use declarations, only: span, spelling
    use procedure_headers, only: language_binding
    use header_syntax, only: header_spec, read_header
    use association_syntax, only: use_spec, use_item, read_use, next_use_item, use_name, use_generic, &
                                 use_rename, use_operator_rename, import_spec, read_import
    use declarations, only: attribute_kind, attr_abstract, attr_extends, attr_public, attr_private, attr_bind, &
                           attr_pass, attr_nopass, attr_deferred, attr_non_overridable, attr_intent, attr_rank
    use scope_syntax, only: read_link
    use array_specs, only: array_spec, read_array_spec
    use coarray_syntax, only: coshape_spec, read_coshape
    use token_syntax, only: find_separator => separator, closing, next_field
    use attribute_objects, only: object_list, attribute_object, read_objects
    use specification_syntax, only: implicit_spec, next_implicit, data_set, next_set, data_constant, next_constant, &
                                    equivalence_object, next_equivalence, next_storage_object
    use form_model, only: statement_form, syntax_part, append_part, implied_parts
    use execution_forms, only: execution_form
    use flint_statements, only: stmt_program, stmt_module, stmt_submodule, stmt_function, stmt_subroutine, stmt_entry
    use flint_statements, only: stmt_allocatable, stmt_asynchronous, stmt_bind, stmt_block_data, stmt_codimension, &
        stmt_common, stmt_contains, stmt_contiguous, stmt_continue, stmt_data, stmt_declaration, stmt_dimension, &
        stmt_end, stmt_enum, stmt_enumeration, stmt_enumerator, stmt_equivalence, stmt_external, stmt_fail_image, &
        stmt_final, stmt_generic, stmt_implicit, stmt_import, stmt_intent, stmt_interface, stmt_intrinsic, &
        stmt_namelist, stmt_optional, stmt_pointer, stmt_private, stmt_procedure, stmt_protected, stmt_public, &
        stmt_save, stmt_sequence, stmt_target, stmt_type, stmt_type_parameter, stmt_use, stmt_value, stmt_volatile
    implicit none
    private
    public :: statement_form, syntax_part, read_form
    integer, parameter :: names_only = 0, type_attributes = 1, binding_attributes = 2, definitions = 3, &
        access_ids = 4, letters = 5, object_names = 6, none_specs = 7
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
        case (stmt_program, stmt_module, stmt_submodule, stmt_function, stmt_subroutine, stmt_entry)
            block
                type(header_spec) :: h
                call read_header(v,st,s,h)
                f%rule = h%rule
                ok = h%complete
                if (h%prefix%first /= 0) call append_part(f,a,b,ok,'prefix',1529,h%prefix%first,h%prefix%last)
            end block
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
                call append_part(f,a,b,ok,'name',0,i,i)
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
            call append_part(f,a,b,ok,'parameter_attr',734,j+1,j+1)
            call list(j+3,b,'parameter_decl',733,definitions)
        case (stmt_declaration)
            associate(d=>st(s)%decl)
                f%rule=merge(737,801,in_type)
                proc=word(a)=='procedure'
                if (proc) f%rule=merge(741,1512,in_type)
                call append_part(f,a,b,ok,'type_spec',0,d%spec%first,d%spec%last)
                if (word(a)=='procedure'.and.d%spec%last>a+2) call append_part(f,a,b,ok,'proc_interface',1513,a+2,d%spec%last-1)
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
                        call append_part(f,a,b,ok,'entity',rule,k,e%tokens%last,k,k)
                        l=e%initialization%first
                        if (l==0) cycle
                        t=merge(743,805,in_type)
                        if (word(a)=='procedure') t=1517
                        call append_part(f,a,b,ok,'initialization',t,l,e%tokens%last,l+1,e%tokens%last)
                        if (word(l)=='=>') then
                            if (word(l+1)=='null'.and.ending(l+2)==e%tokens%last) then
                                call append_part(f,a,b,ok,'null_init',806,l+1,e%tokens%last)
                            else
                                call append_part(f,a,b,ok,'initial_target',merge(1518,744,proc),l+1,e%tokens%last)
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
                call append_part(f,a,b,ok,'name',0,b,b)
            else if (in_type) then
                f%rule=749
                rule=750
                if (word(i)=='(') then
                    if (ending(i)/=i+2.or..not.name(i+1)) return
                    call append_part(f,a,b,ok,'interface',1516,i+1,i+1)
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
                call append_part(f,a,b,ok,'access',807,i+1,i+1)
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
                call append_part(f,a,b,ok,'abstract',0,a,a)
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
                call append_part(f,a,b,ok,'none',0,i,i)
                if (i<b) then
                    if (ending(i+1)/=b) return
                    if (i+2<b) call list(i+2,b-1,'none_spec',869,none_specs)
                end if
            else
                block
                    type(implicit_spec) :: spec
                    do while (next_implicit(v, i, b, spec))
                        associate (t => spec%type_spec, ranges => spec%letters)
                            call append_part(f,a,b,ok,'implicit_spec', 867, t%first, ranges%last+1, t%first, t%last)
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
                if (spec%keyword /= 0) call append_part(f,a,b,ok,'import_mode', 0, spec%keyword, spec%keyword)
                if (spec%names%first /= 0) then
                    do j = spec%names%first, spec%names%last, 2
                        call append_part(f,a,b,ok,'name', 0, j, j)
                    end do
                end if
            end block
        case (stmt_namelist)
            f%rule=871
            do
                if (word(i)/='/'.or..not.name(i+1).or.word(i+2)/='/') return
                call append_part(f,a,b,ok,'group',0,i+1,i+1)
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
                call append_part(f,a,b,ok,'name',0,i,i)
            end if
        case (stmt_end)
            if (f%rule==1504.and.f%link%end_name>0) call generic(f%link%end_name,b)
        case default
            call execution_form(v,st,s,f)
            return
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
        subroutine data_parts()
            type(data_set) :: group
            type(data_constant) :: constant
            type(span) :: field
            integer :: cursor, t, start
            f%rule = 840
            cursor = a+1
            do while (next_set(v, cursor, b, group))
                call append_part(f,a,b,ok,'data_set', 841, group%objects%first, group%values%last+1)
                t = group%objects%first
                do while (next_field(v, t, group%objects%last, field))
                    call append_part(f,a,b,ok,'data_object', 842, field%first, field%last)
                    call implied_parts(v,f,a,b,ok,field,.true.,0)
                end do
                if (t /= 0) ok = .false.
                t = group%values%first
                do while (next_constant(v, t, group%values%last, constant))
                    start = constant%repeat%first
                    if (start == 0) start = constant%value%first
                    call append_part(f,a,b,ok,'data_value', 846, start, constant%value%last, constant%value%first, &
                        constant%value%last)
                    if (constant%repeat%first /= 0) call append_part(f,a,b,ok,'data_repeat', 847, start, constant%repeat%last)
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
                call append_part(f,a,b,ok,'equivalence_set', 874, group%first, group%last)
                t = group%first+1
                count = 0
                do while (next_storage_object(v, t, group%last-1, object))
                    count = count+1
                    call append_part(f,a,b,ok,'storage_object', 875, object%tokens%first, object%tokens%last)
                end do
                if (t /= 0 .or. count < 2) ok = .false.
            end do
            if (cursor /= 0) ok = .false.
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
                if (object%block_prefix%first /= 0) call append_part(f,a,b,ok,'common_block', 0, &
                    object%block_prefix%first, object%block_prefix%last)
                last = max(object%name, object%shape%last, object%coshape%last)
                call append_part(f,a,b,ok,'object', objects%object_rule, object%name, last, object%name, object%name)
                if (object%shape%first /= 0) then
                    call read_array_spec(v, object%shape, shape, deferred=kind == stmt_pointer .or. kind == stmt_allocatable)
                    if (.not. shape%complete) ok = .false.
                    if (kind == stmt_pointer .and. shape%rule /= 822) ok = .false.
                    call append_part(f,a,b,ok,'array_spec', 814, object%shape%first+1, object%shape%last-1)
                end if
                if (object%coshape%first /= 0) then
                    call read_coshape(v, object%coshape, co)
                    if (.not. co%complete) ok = .false.
                    call append_part(f,a,b,ok,'coarray_spec', 809, object%coshape%first+1, object%coshape%last-1)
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
            if (spec%nature /= 0) call append_part(f,a,b,ok,'nature', 1410, spec%nature, spec%nature)
            call append_part(f,a,b,ok,'module', 0, spec%module_token, spec%module_token)
            if (spec%only /= 0) call append_part(f,a,b,ok,'only', 0, spec%only, spec%only+1)
            cursor = spec%list%first
            do while (next_use_item(v, spec, cursor, item))
                associate (local => item%local, remote => item%remote)
                    select case (item%kind)
                    case (use_name)
                        call append_part(f,a,b,ok,'imported', 1412, local%first, local%last)
                    case (use_generic)
                        call generic(local%first, local%last)
                    case (use_rename, use_operator_rename)
                        call append_part(f,a,b,ok,'rename', 1411, local%first, remote%last, remote%first, remote%last)
                        if (item%kind == use_operator_rename) then
                            call append_part(f,a,b,ok,'local_operator', 1414, local%first+2, local%last-1)
                            call append_part(f,a,b,ok,'use_operator', 1415, remote%first+2, remote%last-1)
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
                call append_part(f,a,b,ok,'generic',1508,x,y)
                return
            end if
            if (ending(x+1)/=y) ok=.false.
            select case(word(x))
            case ('read','write')
                if (y/=x+3.or.(word(x+2)/='formatted'.and.word(x+2)/='unformatted')) ok=.false.
                call append_part(f,a,b,ok,'defined_io',1509,x,y,x+2,y-1)
            case ('operator','assignment')
                if (word(x)=='assignment'.and.word(x+2)/='=') ok=.false.
                call append_part(f,a,b,ok,'generic',1508,x,y,x+2,y-1)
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
                call append_part(f,a,b,ok,role,rid,x,y,x+2,y-1)
            else
                call append_part(f,a,b,ok,role,rid,x,y)
            end if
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
                        call append_part(f,a,b,ok,role,id,x,y,x+2,y)
                    else
                        call append_part(f,a,b,ok,role,id,x,y)
                    end if
                case (access_ids)
                    if (x<y) then
                        call generic(x,y)
                    else
                        if (.not.name(x)) ok=.false.
                        call append_part(f,a,b,ok,role,id,x,y)
                    end if
                case (letters)
                    if (x/=y.and.(x+2/=y.or.word(x+1)/='-')) ok=.false.
                    if (.not.name(x).or..not.name(y).or.len_trim(word(x))/=1.or.len_trim(word(y))/=1) ok=.false.
                    call append_part(f,a,b,ok,role,id,x,y)
                case (object_names)
                    if (word(x)=='/'.and.(id==860.or.id==836)) then
                        if (y/=x+2.or.word(y)/='/'.or..not.name(x+1)) ok=.false.
                        call append_part(f,a,b,ok,'common_block',id,x,y,x+1,x+1)
                    else
                        if (.not.name(x)) ok=.false.
                        if (x /= y) ok = .false.
                        call append_part(f,a,b,ok,role,id,x,y,x,x)
                    end if
                case default
                    if (.not.name(x).or.x/=y) ok=.false.
                    if (mode == none_specs .and. word(x)/='external'.and.word(x)/='type') ok=.false.
                    call append_part(f,a,b,ok,role,id,x,y)
                end select
            end do
            if (cursor /= 0) ok = .false.
        end subroutine
    end subroutine
end module
