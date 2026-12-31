! Inspect one expression in a linked project. Regions address primary
! tokens, while inferred nodes and declaration tokens use composed views.
module expression_report
    use iso_fortran_env, only: error_unit
    use inclusion, only: source_locations
    use flint_semantics, only: semantic_index, region_list, type_fact, reference_binding, expression_requirement, &
        assignment_check, assignment_workspace, assignment_reason_label, argument_status_label, argument_reason_label, &
        kind_unknown, require_any, requirement_category, requirement_rank, parse_label,lexical_form
    use flint_statements, only: stmt_label,stmt_assignment
    use flint_roles, only: role_label
    use expressions, only: expression_tree,node_label,name_node,reference_node,component_node,literal_node, &
        add,subtract,multiply,divide,power,concat,eq,ge,triplet_node,array_node,group_node
    use expression_access, only: access_label
    use binding_maps, only: data_binding,procedure_binding,intrinsic_binding
    use declared_types, only: type_label,integer_category=>whole,unknown
    use type_facts, only: same_kind
    use array_characteristics, only: unknown_bound
    use json_output, only: json_buffer
    implicit none
    private
    public :: expression_origin,explain_expression,dimensions
    type expression_origin
        type(source_locations) :: locations
        integer, allocatable :: offset(:)
    end type
contains
    function decimal(n) result(text)
        integer, intent(in) :: n
        character(:), allocatable :: text
        character(16) :: digits
        write(digits,'(i0)') n
        text=trim(digits)
    end function

    function dimensions(values,rank,missing) result(text)
        integer, intent(in) :: values(:),rank,missing
        character(:), allocatable :: text
        integer :: dim
        text='null'
        if (rank<0.or.rank>size(values)) return
        text='['
        do dim=1,rank
            if (dim>1) text=text//','
            if (values(dim)==missing) then
                text=text//'null'
            else
                text=text//decimal(values(dim))
            end if
        end do
        text=text//']'
    end function

    subroutine explain_expression(idx,origins,file,row,col,whole,json,status)
        type(semantic_index), intent(inout) :: idx
        type(expression_origin), intent(in) :: origins(:)
        integer, intent(in) :: file,row,col
        logical, intent(in) :: whole,json
        integer, intent(out) :: status
        type(region_list) :: regions
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        type(reference_binding), allocatable :: refs(:)
        type(expression_requirement) :: expected
        type(assignment_workspace) :: work
        type(assignment_check) :: assignment
        type(json_buffer) :: out
        integer, allocatable :: access(:)
        logical, allocatable :: selectors(:)
        integer :: s,t,k,current,shift,line,column,root,best,width,offset
        character(:), allocatable :: path,role,statement
        status=1
        ! Find a physical token, never select whitespace between statements.
        associate(v=>idx%file%source%index%view,raw=>idx%file%source%text)
            line=1
            offset=0
            do while(line<row.and.offset<size(raw))
                offset=offset+1
                if (raw(offset)==achar(10)) line=line+1
            end do
            if (line/=row.or.col>size(raw)-offset) goto 100
            offset=offset+col-1
            do s=1,idx%count()
                do t=v%stmt(s)+1,v%stmt(s+1)
                    if (offset<v%source_lo(t).or.offset>=v%source_hi(t)) cycle
                    call idx%translate(s,current,shift)
                    if (current<=0) cycle
                    call idx%regions(s,regions,.true.)
                    best=0
                    width=huge(0)
                    do k=1,regions%count
                        associate(r=>regions%items(k)%tokens)
                            if (t<r%first.or.t>r%last.or.r%last-r%first>=width) cycle
                            width=r%last-r%first
                            best=k
                        end associate
                    end do
                    if (best==0) cycle
                    call idx%expression(s,regions%items(best),tree,facts,refs,access,selectors)
                    if (tree%root==0) then
                        write(error_unit,'(a)') 'flint explain: expression parse: '//trim(parse_label(tree%status))
                        return
                    end if
                    call origins(file)%locations%locate(v%source_lo(t),path,line,column)
                    if (line/=row) goto 100
                    role=trim(role_label(regions%items(best)%role))
                    statement=trim(stmt_label(idx%items(s)%kind))
                    root=tree%root
                    if (.not.whole) call focus(t+shift)
                    call idx%requirement(s,regions%items(best),expected)
                    if (idx%items(s)%kind==stmt_assignment.or.idx%items(s)%action_kind==stmt_assignment) &
                        assignment=idx%assignment(s,work)
                    call render()
                    status=0
                    return
                end do
            end do
        end associate
100     write(error_unit,'(a)') 'flint explain: no expression at this position'
    contains
        subroutine focus(token)
            integer, intent(in) :: token
            integer :: child,part
            do
                child=tree%nodes(root)%child
                do while(child/=0)
                    if (tree%nodes(child)%first<=token.and.token<=tree%nodes(child)%last) exit
                    child=tree%nodes(child)%next
                end do
                if (child==0) exit
                root=child
            end do
            ! The name in f(x) has no independent result type.
            if (tree%nodes(root)%kind==name_node) then
                part=tree%binding_part(root)
                root=part
                if (tree%component_parent(part)>0) root=tree%component_parent(part)
            end if
        end subroutine

        function binary_evidence(id) result(note)
            integer, intent(in) :: id
            character(:), allocatable :: note
            integer :: left,right
            note=''
            left=tree%nodes(id)%child
            right=tree%nodes(left)%next
            associate(a=>facts(left),b=>facts(right),f=>facts(id))
                if (f%category==unknown) return
                select case(tree%nodes(id)%kind)
                case(add,subtract,multiply,divide,power)
                    if ((a%category==integer_category).neqv.(b%category==integer_category)) then
                        note='kind from the noninteger operand'
                    else if (same_kind(a,b).and.a%kind_form/=kind_unknown) then
                        note='operands have the same kind'
                    else if (tree%nodes(id)%kind==power.and.b%category==integer_category) then
                        note='integer exponent preserves the base kind'
                    else if (f%kind_form==kind_unknown) then
                        note='result kind unresolved'
                    end if
                case(eq:ge)
                    note='comparison yields default logical'
                case(concat)
                    if (f%char_length>=0) note='length is the sum of the operand lengths'
                end select
                if (f%rank>0.and.min(a%rank,b%rank)==0) then
                    if (len(note)>0) note=note//'; '
                    note=note//'scalar expansion preserves the array shape'
                end if
            end associate
        end function

        subroutine render()
            integer :: id,depth
            character(:), allocatable :: reason,check,requirement
            if (json) then
                call out%string('{"path":',path)
                call out%put(',"line":',row)
                call out%put(',"column":',col)
                call out%string(',"statement":',statement)
                call out%string(',"role":',role)
                associate(v=>idx%file%source%index%view,r=>regions%items(best)%tokens)
                    call out%pair(',"region_span":',v%source_lo(r%first),v%source_hi(r%last))
                end associate
                call out%put(',"root":',root)
            else
                print '(a)',path//':'//decimal(row)//':'//decimal(col)//': '//statement//' / '//role
            end if
            if (expected%rule/=0) then
                requirement='R'//decimal(expected%rule)
                if (expected%category/=require_any) requirement=requirement//' '//trim(requirement_category(expected%category))
                if (expected%rank/=require_any) requirement=requirement//' '//trim(requirement_rank(expected%rank))
                if (expected%constant) requirement=requirement//' constant'
                if (expected%variable) requirement=requirement//' variable'
                if (expected%default_kind) requirement=requirement//' default kind'
                check=trim(expected%compare(facts(tree%root)))
                if (json) then
                    call out%string(',"region_requirement":',requirement)
                    call out%string(',"region_check":',check)
                else
                    print '(a)','  full '//role//' requires '//requirement//': '//check
                end if
            end if
            if (assignment%status/=0) then
                check=trim(argument_status_label(assignment%status))
                reason=trim(assignment_reason_label(assignment%reason))
                if (json) then
                    call out%string(',"assignment":',check)
                    if (len(reason)>0) call out%string(',"assignment_reason":',reason)
                else
                    if (len(reason)>0) check=check//' ('//reason//')'
                    print '(a)','  assignment: '//check
                end if
            end if
            if (json) call out%put(',"nodes":[')
            id=root
            depth=0
            do
                call show_node(id,depth)
                if (tree%nodes(id)%child/=0) then
                    id=tree%nodes(id)%child
                    depth=depth+1
                    cycle
                end if
                do while(id/=root)
                    if (tree%nodes(id)%next/=0) exit
                    id=tree%nodes(id)%parent
                    depth=depth-1
                end do
                if (id==root) exit
                id=tree%nodes(id)%next
            end do
            if (json) then
                call out%put(']}')
                call out%finish()
            end if
        end subroutine

        subroutine show_node(id,depth)
            integer, intent(in) :: id,depth
            integer :: a,b,part,src,token,opening,at,ln,cc,j,rule
            type(lexical_form) :: literal
            character(:), allocatable :: text,category,kind,rank,shape,why,source,details,typename,usage,args,note
            associate(n=>tree%nodes(id),f=>facts(id),v=>idx%file%source%index%view)
                a=n%first-shift
                b=n%last-shift
                ! Keep output linear even for a long chain of operators.
                text=''
                do j=n%first,min(n%last,n%first+47)
                    if (j>n%first) text=text//' '
                    text=text//idx%spelling(j)
                end do
                if (n%last-n%first>=48) text=text//' ...'
                category=trim(type_label(f%category))
                typename=''
                if (f%type_name>0) then
                    typename=idx%spelling(f%type_name)
                else if (f%project_definition>0) then
                    typename=idx%lookup%type_name(f%project_definition)
                end if
                kind='?'
                if (f%kind_form/=kind_unknown) kind=trim(f%kind)
                rank='?'
                if (f%rank>=0) rank=decimal(f%rank)
                shape=dimensions(f%extent,f%rank,-1)
                part=tree%binding_part(id)
                usage=''
                if (n%kind==name_node) usage=trim(access_label(access(id)))
                args=''
                if (refs(id)%argument_status/=0) args=trim(argument_status_label(refs(id)%argument_status))
                why=trim(node_label(n%kind))
                note=''
                rule=n%rule()
                select case(n%kind)
                case(add,subtract,multiply,divide,power,eq:ge,concat)
                    note=binary_evidence(id)
                end select
                select case(n%kind)
                case(name_node,reference_node)
                    select case(refs(part)%kind)
                    case(intrinsic_binding)
                        why='intrinsic'
                    case(procedure_binding)
                        why='procedure'
                    case(data_binding)
                        why='data'
                        if (n%kind==reference_node) why='data reference'
                    case default
                        why='unresolved'
                        if (refs(part)%declaration_token>0) why='data'
                    end select
                    if (f%associate_token/=0) why='associate name'
                    if (f%index_token/=0) why='index'
                case(literal_node)
                    why='literal'
                    call idx%lexical(n%first,literal)
                    rule=literal%rule
                case(add,subtract,multiply,divide,power)
                    why='arithmetic operator'
                case(eq:ge)
                    why='comparison'
                case(concat)
                    why='character concatenation'
                case(component_node)
                    why='component selection'
                case(triplet_node)
                    why='section triplet'
                case(array_node)
                    why='array constructor'
                case(group_node)
                    why='parenthesized expression'
                end select
                at=-1
                src=0
                if (n%kind==name_node.or.n%kind==reference_node) then
                    associate(ref=>refs(part))
                        call idx%declaration(ref,src,token)
                        opening=max(ref%local_function,ref%local_subroutine)
                        if (max(f%associate_token,f%index_token)>0) then
                            src=file
                            at=idx%context%source_lo(max(f%associate_token,f%index_token))
                        else if (token>0) then
                            if (src==0) src=file
                            if (token<=size(origins(src)%offset)) at=origins(src)%offset(token)
                        else if (opening>0) then
                            src=file
                            at=idx%context%source_lo(idx%scopes(opening)%code)
                        else if (max(ref%project_function,ref%project_subroutine)>0) then
                            call idx%lookup%provider(ref,src,offset=at)
                        else if (ref%object_owner==0.and.ref%object_slot>0) then
                            note=trim(ref%module_parameter())
                        end if
                    end associate
                end if
                if (at>=0.and.src>0) call origins(src)%locations%locate(at,source,ln,cc)
                if (json) then
                    if (id/=root) call out%put(',')
                    call out%put('{"id":',id)
                    if (id/=root) call out%put(',"parent":',n%parent)
                    call out%string(',"expression":',text)
                    call out%pair(',"span":',v%source_lo(a),v%source_hi(b))
                    call out%string(',"node":',trim(node_label(n%kind)))
                    call out%string(',"basis":',why)
                    if (len(note)>0) call out%string(',"explanation":',note)
                    if (rule>0) call out%put(',"rule":',rule)
                    if (len(usage)>0) call out%string(',"access":',usage)
                    if (len(args)>0) call out%string(',"arguments":',args)
                    if (refs(id)%argument_reason/=0) &
                        call out%string(',"argument_reason":',trim(argument_reason_label(refs(id)%argument_reason)))
                    call out%string(',"category":',category)
                    if (len(typename)>0) call out%string(',"type_name":',typename)
                    if (kind=='?') then
                        call out%put(',"kind":null')
                    else
                        call out%string(',"kind":',kind)
                    end if
                    if (f%kind_value>0) call out%put(',"kind_value":',f%kind_value)
                    if (f%inquiry_value>0) call out%put(',"inquiry_value":',f%inquiry_value)
                    if (f%char_length>=0) call out%put(',"length":',f%char_length)
                    if (f%integer_value/=unknown_bound) call out%put(',"integer_value":',f%integer_value)
                    if (f%rank<0) then
                        call out%put(',"rank":null')
                    else
                        call out%put(',"rank":',f%rank)
                    end if
                    call out%put(',"shape":'//shape)
                    if (f%rank>0) call out%put(',"lower_bounds":'//dimensions(f%lower,f%rank,unknown_bound))
                    if (f%corank>=0) call out%put(',"corank":',f%corank)
                    if (f%shape_conflict) call out%put(',"shape_conflict":true')
                    if (f%invalid_section) call out%put(',"invalid_section":true')
                    if (allocated(source)) then
                        call out%string(',"declaration":{"path":',source)
                        call out%put(',"line":',ln)
                        call out%put(',"column":',cc)
                        call out%put('}')
                    end if
                    call out%put('}')
                else
                    details=category
                    if (len(typename)>0) details='type('//typename//')'
                    if (len(typename)==0) details=details//' kind='//kind
                    if (f%kind_value>0.and.kind/=decimal(f%kind_value)) details=details//' ('//decimal(f%kind_value)//')'
                    details=details//' rank='//rank
                    if (f%rank>0) details=details//' shape='//shape
                    if (f%corank>0) details=details//' corank='//decimal(f%corank)
                    if (f%char_length>=0) details=details//' length='//decimal(f%char_length)
                    if (f%integer_value/=unknown_bound) details=details//' value='//decimal(f%integer_value)
                    if (f%inquiry_value>0) details=details//' inquiry='//decimal(f%inquiry_value)
                    if (f%shape_conflict) details=details//' (shape conflict)'
                    if (f%invalid_section) details=details//' (invalid section)'
                    if (n%kind==triplet_node) details='section bounds'
                    if (part/=id.and.f%category==unknown) details='reference name'
                    if (rule>0) why=why//' R'//decimal(rule)
                    if (len(note)>0) why=why//': '//note
                    if (len(usage)>0) why=why//', '//usage
                    if (len(args)>0) why=why//', arguments: '//args
                    if (refs(id)%argument_reason/=0) why=why//' ('//trim(argument_reason_label(refs(id)%argument_reason))//')'
                    if (allocated(source)) why=why//' at '//source//':'//decimal(ln)//':'//decimal(cc)
                    print '(a)',repeat('  ',min(depth,32))//text//' : '//details//' ['//why//']'
                end if
            end associate
        end subroutine
    end subroutine
end module
