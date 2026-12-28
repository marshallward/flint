! Intraprocedural scalar read-after-write dependencies. Keep each read
! occurrence distinct even when two operands have the same producer.
module data_dependencies
    use control_flow, only: flow_graph
    use reaching_definitions, only: reaching_info
    implicit none
    private
    public :: data_graph, data_edge, data_node, build_data_graph

    type data_node
        integer :: action=0
        logical :: barrier=.false., unknown=.false.
    end type
    type data_edge
        integer :: source,target,token,declaration
        logical :: unknown
    end type
    type data_graph
        type(data_node), allocatable :: nodes(:)
        type(data_edge), allocatable :: edges(:)
    end type
contains
    subroutine build_data_graph(g,info,graph)
        type(flow_graph), intent(in) :: g
        type(reaching_info), intent(in) :: info
        type(data_graph), intent(out) :: graph
        type(data_node), allocatable :: nodes(:)
        integer :: i,j,n

        if (.not.allocated(info%reads)) return
        allocate(nodes(size(g%actions)))
        do i=1,size(info%barriers)
            j=info%barriers(i)
            nodes(j)=data_node(j,barrier=.true.)
        end do
        n=0
        do i=1,size(info%reads)
            associate(r=>info%reads(i))
                n=n+size(r%definitions)+merge(1,0,r%entry)
            end associate
        end do
        allocate(graph%edges(n))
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
        graph%nodes=pack(nodes,nodes%action/=0)
    contains
        subroutine connect(source)
            integer, intent(in) :: source
            nodes(source)%action=source
            n=n+1
            associate(r=>info%reads(i))
                graph%edges(n)=data_edge(source,r%action,r%token,r%declaration,r%unknown)
            end associate
        end subroutine
    end subroutine
end module data_dependencies
