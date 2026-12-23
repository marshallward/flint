! On-demand grammar for specification and control statements. Keep
! original token numbers even for repeated or macro-generated names.
module statement_forms
    use syntax, only: statement
    use expansion, only: semantic_source
    use declarations, only: span, spelling, group_end
    use procedure_headers, only: language_binding
    use association_syntax, only: use_spec, use_item, read_use, next_use_item, use_name, use_generic, &
                                 use_rename, use_operator_rename, import_spec, read_import
    use declarations, only: attribute_kind, attr_abstract, attr_extends, attr_public, attr_private, attr_bind, &
                           attr_pass, attr_nopass, attr_deferred, attr_non_overridable, attr_intent, attr_rank
    use scope_syntax, only: construct_link, read_link
    use array_specs, only: array_spec, read_array_spec
    use coarray_syntax, only: coshape_spec, read_coshape
    use attribute_objects, only: object_list, attribute_object, read_objects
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
                call list(i+1,j-1,'type_attr',728)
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
            call list(j+3,b,'parameter_decl',733)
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
                call list(i,b,'enumerator',762)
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
                    call list(i+1,j-1,'binding_attr',752)
                    i=j
                end if
                if (word(i)=='::') i=i+1
                call list(i,b,'binding',rule)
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
                call list(i,b,'access_id',831)
            end if
        case (stmt_implicit)
            f%rule=866
            if (word(i)=='none') then
                call add('none',0,i,i)
                if (i<b) then
                    if (ending(i+1)/=b) return
                    if (i+2<b) call list(i+2,b-1,'none_spec',869)
                end if
            else
                call list(i,b,'implicit_spec',867)
            end if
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
        case (stmt_dimension, stmt_target, stmt_allocatable, stmt_pointer, stmt_codimension)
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
            if (kind /= stmt_save .or. a /= b) call list(i, b, 'object', rule)
        case (stmt_allocate)
            f%rule=929
            if (ending(i)/=b) return
            j=find(i+1,b-1,'::')
            if (j<b) then
                call add('type_spec',0,i+1,j-1)
                i=j
            end if
            call list(i+1,b-1,'allocation',933)
        case (stmt_assignment)
            j=find(a,b,'=>')
            if (j<=b.and.j>a) then
                f%rule=1034
                k=a
                do while(k<j)
                    if (word(k)=='(') then
                        r=ending(k)
                        if (r==0) return
                        if (r==j-1) exit
                        k=r
                    end if
                    k=k+1
                end do
                call add('pointer_object',0,a,k-1)
                if (k<j) call bounds(k,j-1,.true.)
                call add('target',0,j+1,b)
            else
                f%rule=1033
            end if
            if (st(st(s)%parent)%kind == stmt_where) call add('where_assignment', 1046, a, b)
            if (st(st(s)%parent)%kind == stmt_forall) call add('forall_assign', 1054, a, b)
        case (stmt_nullify)
            f%rule=942
            if (ending(i)/=b) return
            call list(i+1,b-1,'pointer_object',943)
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
            ending=0
            if (word(n)=='('.or.word(n)=='['.or.word(n)=='(/') ending=group_end(v%text,v%lo,v%hi,n,b)
        end function
        integer function find(first,last,key) result(n)
            integer, intent(in) :: first,last
            character(*), intent(in) :: key
            n=first
            do while(n<=last)
                if (word(n)==key) return
                select case(word(n))
                case ('(','[','(/')
                    n=ending(n)
                    if (n==0.or.n>last) then
                        ok=.false.
                        n=last+1
                        return
                    end if
                end select
                n=n+1
            end do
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
        subroutine attribute_parts()
            type(object_list) :: objects
            type(attribute_object) :: object
            type(array_spec) :: shape
            type(coshape_spec) :: co
            integer :: last

            objects = read_objects(v, st(s), s)
            f%rule = objects%rule
            do while (objects%next(v, object))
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
        subroutine attribute(x, y, role, id, attr)
            integer, intent(in) :: x, y, id, attr
            character(*), intent(in) :: role
            integer :: rid
            rid=id
            if (role=='type_attr') then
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
            else if (role=='binding_attr') then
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
        recursive subroutine list(first,last,role,id)
            integer, intent(in) :: first,last,id
            character(*), intent(in) :: role
            integer :: x,y,m,n
            x=first
            do
                y=find(x,last,',')-1
                if (y<x) then
                    ok=.false.
                    return
                end if
                select case(role)
                case ('type_attr','binding_attr')
                    call attribute(x, y, role, id, attribute_kind(word(x)))
                case ('binding','parameter_decl','enumerator')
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
                case ('access_id')
                    if (x<y) then
                        call generic(x,y)
                    else
                        if (.not.name(x)) ok=.false.
                        call add(role,id,x,y)
                    end if
                case ('implicit_spec')
                    m=x+1
                    if (word(x)=='double') m=m+1
                    if (word(m)=='*') m=m+2
                    n=ending(m)
                    if (n>0.and.n<y) m=n+1
                    if (ending(m)/=y) then
                        ok=.false.
                        return
                    end if
                    call add(role,id,x,y,x,m-1)
                    call list(m+1,y-1,'letter',868)
                case ('letter')
                    if (x/=y.and.(x+2/=y.or.word(x+1)/='-')) ok=.false.
                    if (.not.name(x).or..not.name(y).or.len_trim(word(x))/=1.or.len_trim(word(y))/=1) ok=.false.
                    call add(role,id,x,y)
                case ('object')
                    if (word(x)=='/'.and.(id==860.or.id==836)) then
                        if (y/=x+2.or.word(y)/='/'.or..not.name(x+1)) ok=.false.
                        call add('common_block',id,x,y,x+1,x+1)
                    else
                        if (.not.name(x)) ok=.false.
                        if (x /= y) ok = .false.
                        call add(role,id,x,y,x,x)
                    end if
                case ('allocation')
                    if (.not.name(x)) ok=.false.
                    if (word(x+1)=='=') then
                        call add('alloc_opt',930,x,y,x+2,y)
                    else
                        call add(role,id,x,y)
                        m=x+1
                        do while(m<=y)
                            if (word(m)=='(') then
                                n=ending(m)
                                if (n==0.or.n>y) then
                                    ok=.false.
                                    return
                                end if
                                if (n==y.or.word(n+1)=='[') call bounds(m,n,.false.)
                                m=n+1
                            else if (word(m)=='[') then
                                if (ending(m)/=y) ok=.false.
                                exit
                            else if (word(m)=='%'.and.name(m+1)) then
                                m=m+2
                            else
                                ok=.false.
                                exit
                            end if
                        end do
                    end if
                case ('pointer_object')
                    if (.not.name(x)) ok=.false.
                    call add(role,id,x,y)
                case default
                    if (.not.name(x).or.x/=y) ok=.false.
                    if (role=='none_spec'.and.word(x)/='external'.and.word(x)/='type') ok=.false.
                    call add(role,id,x,y)
                end select
                if (y==last) exit
                x=y+2
            end do
        end subroutine
    end subroutine
end module
