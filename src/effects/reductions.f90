! Recognize a single accumulator update in a loop with a carried RAW
! edge. This is evidence for review, not permission to reassociate.
module reduction_analysis
    use control_flow, only: flow_graph
    use data_dependencies, only: data_graph, data_edge
    use loop_dependencies, only: loop_summary
    use flint_semantics, only: semantic_index, region_list, expression_tree, type_fact, reference_binding, &
        parse_complete, arguments_valid
    use flint_roles, only: role_rhs
    use flint_statements, only: stmt_assignment
    use expressions, only: add, multiply, reference_node, name_node, group_node
    use binding_maps, only: intrinsic_binding, data_binding, procedure_binding, indirect_binding
    use declared_types, only: whole, floating, cmplx_type
    use type_facts, only: same_kind
    use declarations, only: same_name, spelling
    implicit none
    private
    public :: reduction_candidate, find_reductions, element_update

    type reduction_candidate
        integer :: action=0, token=0
        character(7) :: operation='', value_type=''
        logical :: element=.false.
    contains
        procedure :: caution
    end type
contains
    function caution(self) result(text)
        class(reduction_candidate), intent(in) :: self
        character(:), allocatable :: text
        logical :: extremum
        extremum=self%operation=='minimum'.or.self%operation=='maximum'
        if (self%value_type=='integer') then
            text=''
            if (.not.extremum) text='Check intermediate integer overflow before regrouping.'
        else if (extremum) then
            text='Check NaNs and signed zeros before changing comparison order.'
        else
            text='Reassociation can change rounding and IEEE exceptions.'
        end if
    end function

    ! Shifted stencils can also have a RAW edge to the same statement.
    elemental logical function element_update(edge)
        type(data_edge), intent(in) :: edge
        element_update=edge%kind=='RAW'.and.edge%source==edge%target.and.allocated(edge%axes)
        if (element_update) element_update=any(.not.edge%axes%constrained)
    end function

    subroutine find_reductions(idx,g,deps,loop,results)
        type(semantic_index), intent(in) :: idx
        type(flow_graph), intent(in) :: g
        type(data_graph), intent(in) :: deps
        type(loop_summary), intent(in) :: loop
        type(reduction_candidate), allocatable, intent(out) :: results(:)
        type(reduction_candidate) :: candidate
        type(region_list) :: regions
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        type(reference_binding), allocatable :: refs(:)
        integer :: i,j,s,n,closing
        allocate(results(size(loop%carried)))
        n=0
        closing=idx%items(g%actions(loop%header)%statement)%closing
        do i=1,size(loop%carried)
            associate(e=>deps%edges(loop%carried(i)))
                if (e%kind/='RAW'.or.e%source/=e%target) cycle
                if (allocated(e%axes).and..not.element_update(e)) cycle
                if (g%actions(e%source)%kind/=stmt_assignment) cycle
                if (.not.single_update(e)) cycle
                s=g%actions(e%source)%statement
                call idx%regions(s,regions,access=.true.)
                do j=1,regions%count
                    if (regions%items(j)%role/=role_rhs) cycle
                    call idx%expression(s,regions%items(j),tree,facts,refs,resolve_data=.true.)
                    if (tree%status/=parse_complete.or.tree%root==0) exit
                    candidate=classify(e)
                    if (candidate%action==0) exit
                    n=n+1
                    results(n)=candidate
                    exit
                end do
            end associate
        end do
        if (n<size(results)) results=results(:n)
    contains
        ! Reject scans, multiple updates and repeated accumulator operands,
        ! including uses in tests and subscripts that have no carried edge.
        logical function single_update(e) result(ok)
            type(data_edge), intent(in) :: e
            integer :: a,t,mentions
            ok=.false.
            mentions=0
            associate(v=>idx%context)
                do a=loop%header,size(g%actions)
                    if (g%actions(a)%statement>closing) exit
                    if (g%actions(a)%first<=0) cycle
                    do t=g%actions(a)%first,g%actions(a)%last
                        if (.not.same_name(v%text,v%lo,v%hi,v%hash,t,e%token)) cycle
                        if (a/=e%source) return
                        mentions=mentions+1
                    end do
                end do
            end associate
            ok=mentions==2
        end function

        integer function ungroup(id) result(k)
            integer, intent(in) :: id
            k=id
            do while(tree%nodes(k)%kind==group_node)
                k=tree%nodes(k)%child
            end do
        end function

        function classify(e) result(c)
            type(data_edge), intent(in) :: e
            type(reduction_candidate) :: c
            integer :: root,arg,k,t
            root=ungroup(tree%root)
            if (facts(root)%rank/=0) return
            if (any(refs(:tree%count)%kind==procedure_binding.or.refs(:tree%count)%kind==indirect_binding)) return
            select case(facts(root)%category)
            case(whole)
                c%value_type='integer'
            case(floating)
                c%value_type='real'
            case(cmplx_type)
                c%value_type='complex'
            case default
                return
            end select
            associate(nodes=>tree%nodes,v=>idx%context)
                arg=nodes(root)%child
                select case(nodes(root)%kind)
                case(add)
                    c%operation='sum'
                case(multiply)
                    c%operation='product'
                case(reference_node)
                    if (refs(root)%kind/=intrinsic_binding.or.refs(root)%argument_status/=arguments_valid) return
                    if (nodes(arg)%kind/=name_node) return
                    t=nodes(arg)%token
                    select case(spelling(v%text,v%lo,v%hi,t))
                    case('min')
                        c%operation='minimum'
                    case('max')
                        c%operation='maximum'
                    case default
                        return
                    end select
                    arg=nodes(arg)%next
                case default
                    return
                end select
                do while(arg/=0)
                    k=ungroup(arg)
                    if (nodes(k)%first==e%token.and.any(nodes(k)%kind==[name_node,reference_node])) then
                        ! Bare names carry the declaration directly; a
                        ! reference also needs to resolve as array data.
                        if (refs(k)%declaration_token/=e%declaration) return
                        if (nodes(k)%kind==reference_node.and.refs(k)%kind/=data_binding) return
                        if (facts(k)%rank/=0.or.facts(k)%category/=facts(root)%category) return
                        if (.not.same_kind(facts(k),facts(root))) return
                        c%action=e%source
                        c%token=e%token
                        c%element=allocated(e%axes)
                        return
                    end if
                    arg=nodes(arg)%next
                end do
            end associate
        end function
    end subroutine
end module reduction_analysis
