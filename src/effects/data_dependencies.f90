! Intraprocedural data dependencies. Keep each read
! occurrence distinct even when two operands have the same producer.
module data_dependencies
    use control_flow, only: flow_graph, flow_origin, flow_successors
    use reaching_definitions, only: reaching_info
    use flint_semantics, only: semantic_index
    use flint_flow, only: distance_axis
    implicit none
    private
    public :: data_graph, data_edge, data_node, array_issue, build_data_graph, analyze_data_dependencies
    ! One loop-relative subscript of a tracked, non-component element.
    ! Dimension is a source position, not a physical memory stride.
    type, public :: indexed_access
        integer :: index_token,token,dimension
        logical :: write
    end type

    ! Filter against enclosing DO openings only. A single opening
    ! identifies an individual axis group in a partial distance.
    type array_issue
        integer :: token
        character(24) :: cause
        integer :: first=1,last=huge(0)
    end type
    type data_node
        integer :: action=0
        logical :: barrier=.false., unknown=.false., order_unknown=.false.
        logical :: array_access=.false., array_unknown=.false.
        logical :: element_write=.false.
        logical :: ieee_gap=.false., alias_gap=.false.
        type(array_issue), allocatable :: array_issues(:)
    end type
    type data_edge
        integer :: source,target,token,declaration
        logical :: unknown
        character(3) :: kind='RAW'
        integer :: write_token=0
        integer :: source_token=0,target_token=0
        type(distance_axis), allocatable :: axes(:)
    end type
    type data_graph
        type(data_node), allocatable :: nodes(:)
        type(data_edge), allocatable :: edges(:)
        type(flow_origin) :: origin
        logical :: loop_ready=.false.
    end type
    interface
        module subroutine analyze_data_dependencies(idx,g,info,graph,file_id,forward,accesses)
            type(semantic_index), intent(inout) :: idx
            type(flow_graph), intent(in) :: g
            type(reaching_info), intent(out) :: info
            type(data_graph), intent(out) :: graph
            integer, optional, intent(in) :: file_id
            type(flow_successors), optional, intent(out) :: forward
            type(indexed_access), allocatable, optional, intent(out) :: accesses(:)
        end subroutine
        module subroutine graph_with_arrays(idx,g,info,graph,file_id)
            type(semantic_index), intent(inout) :: idx
            type(flow_graph), intent(in) :: g
            type(reaching_info), intent(in) :: info
            type(data_graph), intent(out) :: graph
            integer, optional, intent(in) :: file_id
        end subroutine
    end interface
contains
    subroutine build_data_graph(g,info,graph,idx,file_id)
        type(flow_graph), intent(in) :: g
        type(reaching_info), intent(in) :: info
        type(data_graph), intent(out) :: graph
        type(semantic_index), optional, intent(inout) :: idx
        integer, optional, intent(in) :: file_id
        type(data_node), allocatable :: nodes(:)

        if (.not.allocated(info%reads)) return
        if (.not.info%origin%matches(g%origin).or.allocated(g%problem)) return
        if (present(idx)) then
            if (.not.g%origin%snapshot%matches(idx%context%snapshot)) return
            call graph_with_arrays(idx,g,info,graph,file_id)
        else
            graph%origin=g%origin
            allocate(nodes(size(g%actions)))
            call scalar_edges(info,nodes,graph%edges)
            graph%nodes=pack(nodes,nodes%action/=0)
        end if
    end subroutine

    subroutine scalar_edges(info,nodes,edges)
        type(reaching_info), intent(in) :: info
        type(data_node), intent(inout) :: nodes(:)
        type(data_edge), allocatable, intent(out) :: edges(:)
        integer :: i,j,n,k
        do i=1,size(info%barriers)
            j=info%barriers(i)
            nodes(j)%action=j
            nodes(j)%barrier=.true.
        end do
        n=0
        do i=1,size(info%reads)
            associate(r=>info%reads(i))
                n=n+size(r%definitions)+merge(1,0,r%entry)
            end associate
        end do
        if (allocated(info%writes)) then
            do i=1,size(info%writes)
                associate(w=>info%writes(i))
                    n=n+size(w%definitions)+size(w%reads)
                end associate
            end do
        end if
        allocate(edges(n))
        n=0
        do i=1,size(info%reads)
            associate(r=>info%reads(i))
                nodes(r%action)%action=r%action
                if (r%unknown) nodes(r%action)%unknown=.true.
                ! The CFG reserves action 1 for procedure entry.
                if (r%entry) call connect(1)
                do j=1,size(r%definitions)
                    call connect(r%definitions(j))
                end do
            end associate
        end do
        if (allocated(info%writes)) then
            do i=1,size(info%writes)
                associate(w=>info%writes(i))
                    nodes(w%action)%action=w%action
                    nodes(w%action)%order_unknown=w%reads_unknown.or.w%unknown
                    do j=1,size(w%reads)
                        k=w%reads(j)
                        n=n+1
                        edges(n)=data_edge(info%reads(k)%action,w%action,info%reads(k)%token, &
                            w%declaration,w%reads_unknown,'WAR',w%token)
                    end do
                    do j=1,size(w%definitions)
                        n=n+1
                        edges(n)=data_edge(w%definitions(j),w%action,w%token,w%declaration, &
                            w%unknown,'WAW',w%token)
                    end do
                end associate
            end do
        end if
    contains
        subroutine connect(source)
            integer, intent(in) :: source
            nodes(source)%action=source
            n=n+1
            associate(r=>info%reads(i))
                edges(n)=data_edge(source,r%action,r%token,r%declaration,r%unknown)
            end associate
        end subroutine
    end subroutine
end module data_dependencies
