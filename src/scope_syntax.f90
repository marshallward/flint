! Direct children and contiguous parts of one primary scoping unit.
! Statement intervals include complete nested constructs. Never walk a
! contained procedure's body to find its parent's CONTAINS or first action.
module scope_syntax
    use syntax, only: statement
    use declarations, only: span, spelling, group_end
    use expansion, only: semantic_source
    use symbols, only: same_name
    use attribute_objects, only: object_list, attribute_object, read_objects
    use flint_statements, only: stmt_allocatable, stmt_assignment, stmt_associate, stmt_asynchronous, stmt_bind, &
        stmt_block, stmt_block_data, stmt_branch, stmt_change, stmt_codimension, stmt_common, stmt_contains, &
        stmt_contiguous, stmt_critical, stmt_cycle, stmt_data, stmt_declaration, stmt_dimension, stmt_do, stmt_empty, &
        stmt_end, stmt_end_block_data, stmt_end_construct, stmt_entry, stmt_enum, stmt_enumeration, stmt_equivalence, &
        stmt_exit, stmt_external, stmt_forall, stmt_format, stmt_function, stmt_generic, stmt_guard, stmt_if, &
        stmt_if_stmt, stmt_implicit, stmt_import, stmt_include, stmt_intent, stmt_interface, stmt_intrinsic, &
        stmt_module, stmt_namelist, stmt_optional, stmt_other, stmt_parameter, stmt_pointer, stmt_private, &
        stmt_procedure, stmt_program, stmt_protected, stmt_public, stmt_save, stmt_select, stmt_submodule, &
        stmt_subroutine, stmt_target, stmt_type, stmt_use, stmt_value, stmt_volatile, stmt_where
    implicit none
    private
    public :: scope_parts, construct_link, read_parts, read_link, statement_candidate
    type scope_parts
        type(span) :: specification,implicit_part,execution,subprograms,components,bindings,interfaces
        integer :: opening=0,closing=0,contains_token=0,subprogram_rule=0
        logical :: complete=.false.,ambiguous=.false.
    end type
    type construct_link
        integer :: opening=0,closing=0,name=0,end_name=0,target=0,rule=0
        logical :: matches=.true.
    end type
contains
    logical function statement_candidate(v,st,s) result(found)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:)
        integer, intent(in) :: s
        integer :: a,j,k,t
        type(span) :: shape
        type(object_list) :: objects
        type(attribute_object) :: object
        found=.false.
        if (st(s)%parent/=st(s)%scope.or..not.bare(s)) return
        a=st(s)%code
        do j=s-1,1,-1
            if (j==st(s)%scope) exit
            if (st(j)%scope/=st(s)%scope) cycle
            select case(st(j)%kind)
            case (stmt_declaration)
                do k=1,size(st(j)%decl%entities)
                    t=st(j)%decl%entities(k)%tokens%first
                    if (.not.same_name(v%text,v%lo,v%hi,v%hash,t,a)) cycle
                    shape = st(j)%decl%shape(k)
                    if (shape%first/=0) return
                end do
            case (stmt_dimension, stmt_target, stmt_allocatable, stmt_pointer)
                objects = read_objects(v, st(j), j)
                do while (objects%next(v, object))
                    if (object%shape%first == 0) cycle
                    if (same_name(v%text, v%lo, v%hi, v%hash, object%name, a)) return
                end do
            case (stmt_assignment)
                if (.not.bare(j)) return
            case default
                if (index('EeC', st(j)%tag) > 0 .and. st(j)%kind /= stmt_format) return
            end select
        end do
        found=.true.
    contains
        logical function bare(n)
            integer, intent(in) :: n
            integer :: i,b
            bare=.false.
            i=st(n)%code+1
            b=v%stmt(n+1)
            if (i+3>b) return
            if (word(i)/='(') return
            i=i+1
            if (word(i)/=')') then
                do
                    if (i+3>b) return
                    if (v%hash(i)==0) return
                    i=i+1
                    if (word(i)/=',') exit
                    i=i+1
                end do
            end if
            bare=word(i)==')'.and.word(i+1)=='='
        end function
        function word(i) result(w)
            integer, intent(in) :: i
            character(16) :: w
            w=spelling(v%text,v%lo,v%hi,i)
        end function
    end function

    subroutine read_parts(v,st,s,parts)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:)
        integer, intent(in) :: s
        type(scope_parts), intent(out) :: parts
        integer :: i,j,last,first,implicit_start
        logical :: spec
        select case(st(s)%kind)
        case (stmt_program, stmt_module, stmt_submodule, stmt_function, stmt_subroutine, stmt_procedure, &
              stmt_block_data, stmt_block, stmt_type, stmt_interface)
        case default
            return
        end select
        if (st(s)%kind == stmt_procedure .and. .not. st(s)%opens) return
        parts%opening=s
        parts%closing=st(s)%closing
        last=parts%closing-1
        if (last<0) return
        first=s+1
        if (s>=size(v%stmt)) then
            first=1
            do while(first<=last)
                if (v%stmt(first)+1==st(s)%code) exit
                first=first+1
            end do
        end if
        if (st(s)%kind == stmt_interface) then
            if (last>=first) parts%interfaces=span(first,last)
            parts%complete=.true.
            return
        end if
        spec=.true.
        implicit_start=first
        i=first
        do while(i<=last)
            j=max(i,st(i)%closing)
            if (j>last.or.(st(i)%opens.and.st(i)%closing==0)) return
            if (st(i)%kind == stmt_contains) then
                parts%contains_token=st(i)%code
                select case(st(s)%kind)
                case (stmt_type)
                    parts%bindings=span(i,last)
                case (stmt_module, stmt_submodule)
                    parts%subprogram_rule=1407
                    parts%subprograms=span(i,last)
                case default
                    parts%subprogram_rule=511
                    parts%subprograms=span(i,last)
                end select
                exit
            end if
            if (st(s)%kind == stmt_type) then
                if (st(i)%kind == stmt_declaration) then
                    if (parts%components%first==0) parts%components%first=i
                    parts%components%last=j
                end if
            else
                if (spec) then
                    select case(st(i)%kind)
                    case (stmt_use, stmt_import)
                        implicit_start=j+1
                    case (stmt_implicit)
                        parts%implicit_part=span(implicit_start,i)
                    case (stmt_type, stmt_enum, stmt_enumeration, stmt_generic, stmt_interface, stmt_parameter, &
                          stmt_procedure, stmt_declaration, stmt_data, stmt_format, stmt_entry, stmt_empty, &
                          stmt_public, stmt_private, stmt_optional, stmt_external, stmt_dimension, stmt_save, &
                          stmt_intrinsic, stmt_allocatable, stmt_asynchronous, stmt_bind, stmt_codimension, &
                          stmt_common, stmt_contiguous, stmt_equivalence, stmt_intent, stmt_pointer, stmt_protected, &
                          stmt_target, stmt_value, stmt_volatile, stmt_namelist)
                    case (stmt_assignment)
                        spec=statement_candidate(v,st,i)
                        if (spec) parts%ambiguous=.true.
                    case (stmt_other, stmt_include)
                        parts%ambiguous=.true.
                    case default
                        spec=.false.
                    end select
                end if
                if (spec) then
                    parts%specification=span(first,j)
                else
                    if (parts%execution%first==0) parts%execution%first=i
                    parts%execution%last=j
                end if
            end if
            i=j+1
        end do
        parts%complete=.true.
    end subroutine

    subroutine read_link(v,st,s,c)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:)
        integer, intent(in) :: s
        type(construct_link), intent(out) :: c
        integer :: p,q,b,j,t,owner
        character(16) :: key
        integer :: kind
        logical :: required
        p=st(s)%code
        b=v%stmt(s+1)
        if (p>b) return
        if (st(s)%kind == stmt_if_stmt .and. st(s)%action /= 0) p = st(s)%action
        key=word(p)
        owner=st(s)%parent
        select case(st(s)%kind)
        case (stmt_end_block_data)
            owner=s-1
            do while(owner>0)
                if (st(owner)%kind == stmt_block_data .and. st(owner)%closing == s) exit
                owner=owner-1
            end do
        case (stmt_end, stmt_end_construct)
        case (stmt_cycle, stmt_exit, stmt_if_stmt)
            kind = st(s)%kind
            if (kind == stmt_if_stmt) kind = st(s)%action_kind
            if (kind /= stmt_cycle .and. kind /= stmt_exit) return
            c%rule = merge(1135, 1158, kind == stmt_cycle)
            if (p<b) c%name=p+1
            if (b>p+1.or.v%hash(b)==0) c%matches=.false.
            do while(owner>0)
                if (owner>=size(v%stmt)) exit
                if (st(owner)%kind == stmt_do .or. (kind == stmt_exit .and. c%name /= 0)) then
                    if (c%name==0) then
                        c%target=owner
                        return
                    end if
                    t=construct_name(owner)
                    if (t/=0) then
                        if (same_name(v%text,v%lo,v%hi,v%hash,t,c%name)) then
                            c%target=owner
                            return
                        end if
                    end if
                end if
                owner=st(owner)%parent
            end do
            c%matches=.false.
            return
        case (stmt_branch, stmt_guard)
            c%opening=owner
            c%closing=st(owner)%closing
            c%name=construct_name(owner)
            if (key=='elsewhere'.or.word(p+1)=='where') then
                c%rule=1049
                if (word(p+1)=='('.or.word(p+2)=='(') c%rule=1048
            else if (st(s)%kind == stmt_branch) then
                c%rule=merge(1138,1139,key=='elseif'.or.word(p+1)=='if')
            else
                select case(key)
                case ('case')
                    c%rule=1144
                case ('rank')
                    c%rule=1152
                case default
                    c%rule=1156
                end select
            end if
            ! The optional name can itself be THEN, DEFAULT or WHERE.
            q=p+1
            if (key=='else'.and.(word(q)=='where'.or.word(q)=='if')) q=q+1
            if (key=='class'.or.key=='type') q=q+1
            if (word(q)=='default') q=q+1
            if (word(q)=='(') then
                q=group_end(v%text,v%lo,v%hi,q,b)+1
                if (q==1) c%matches=.false.
            end if
            if (c%rule==1138) then
                if (word(q)/='then') c%matches=.false.
                q=q+1
            end if
            if (q<=b) then
                if (q/=b.or.v%hash(b)==0) c%matches=.false.
                c%end_name=b
            end if
            call check_name(.false.)
            return
        case default
            if (st(s)%opens .or. st(s)%kind == stmt_block_data) then
                c%opening=s
                c%closing=st(s)%closing
                c%name=construct_name(s)
                if (st(s)%kind == stmt_block) c%rule = 1108
            end if
            return
        end select
        if (owner==0) then
            c%matches=.false.
            return
        end if
        c%opening=owner
        c%closing=s
        kind=st(owner)%kind
        c%name=construct_name(owner)
        required=.false.
        select case(kind)
        case (stmt_program)
            c%rule=1403
        case (stmt_module)
            c%rule=1406
        case (stmt_submodule)
            c%rule=1419
        case (stmt_block_data)
            c%rule=1422
        case (stmt_function)
            c%rule=1536
        case (stmt_subroutine)
            c%rule=1540
        case (stmt_procedure)
            c%rule=1543
        case (stmt_interface)
            c%rule=1504
        case (stmt_type)
            c%rule=730
        case (stmt_enum)
            c%rule=763
        case (stmt_enumeration)
            c%rule=769
        case default
            required=.true.
            select case(kind)
            case (stmt_associate)
                c%rule=1106
            case (stmt_block)
                c%rule=1110
            case (stmt_change)
                c%rule=1114
            case (stmt_critical)
                c%rule=1118
            case (stmt_where)
                c%rule=1050
            case (stmt_forall)
                c%rule=1055
            case (stmt_do)
                c%rule=1134
            case (stmt_if)
                c%rule=1140
            case (stmt_select)
                j=st(owner)%code
                c%rule=1145
                if (word(j)=='selectrank'.or.word(j+1)=='rank') c%rule=1153
                if (word(j)=='selecttype'.or.word(j+1)=='type') c%rule=1157
            end select
        end select
        q=p+1
        if (key=='end'.and.q<=b) q=q+1
        if (q <= b .and. kind == stmt_block_data .and. word(q) == 'data') q = q + 1
        if (q <= b .and. kind == stmt_enumeration .and. word(q) == 'type') q = q + 1
        if (q <= b .and. kind == stmt_change .and. word(q) == '(') then
            q=group_end(v%text,v%lo,v%hi,q,b)+1
            if (q==1) c%matches=.false.
        end if
        if (q<=b) then
            c%end_name=q
            if (kind == stmt_interface) then
                j=st(owner)%code+1
                if (b-q/=v%stmt(owner+1)-j) then
                    c%matches=.false.
                    return
                end if
                do t=q,b
                    if (.not.same_name(v%text,v%lo,v%hi,v%hash,t,j+t-q)) c%matches=.false.
                end do
                return
            end if
            if (q/=b.or.v%hash(q)==0) c%matches=.false.
        end if
        call check_name(required)
    contains
        function word(i) result(w)
            integer, intent(in) :: i
            character(16) :: w
            w=''
            if (i>0.and.i<=b) w=spelling(v%text,v%lo,v%hi,i)
        end function
        integer function construct_name(i) result(name)
            integer, intent(in) :: i
            integer :: k,last
            name=0
            if (i<=0.or.i>=size(v%stmt)) return
            k=st(i)%code
            last=v%stmt(i+1)
            if (k>=v%stmt(i)+3) then
                if (word(k-1)==':') name=k-2
            end if
            if (name/=0) return
            name=st(i)%name
            select case(st(i)%kind)
            case (stmt_block_data)
                if (last>=k+merge(2,1,word(k)=='block')) name=last
            case (stmt_enumeration)
                name=last
            case (stmt_enum)
                if (word(last-1)=='::') name=last
            end select
        end function
        subroutine check_name(mandatory)
            logical, intent(in) :: mandatory
            if (c%end_name==0) then
                if (mandatory.and.c%name/=0) c%matches=.false.
            else if (c%name==0) then
                c%matches=.false.
            else if (.not.same_name(v%text,v%lo,v%hi,v%hash,c%name,c%end_name)) then
                c%matches=.false.
            end if
        end subroutine
    end subroutine
end module
