! Resolved calls use project-wide unit indices. A traversal follows either
! adjacency list, but every exported edge points from caller to callee.
module graphs
    use termination, only: exit_status
    use iso_fortran_env, only: error_unit
    implicit none
    private
    public :: graph_options, graph_node, connect, export_graphs
    integer, parameter, public :: graph_none=0, graph_dot=1, graph_d2=2
    character(3), parameter, public :: graph_label(*) = [character(3) :: 'dot', 'd2']
    type graph_options
        integer :: format=graph_none
        integer :: depth=1
        logical :: include_private=.false., html=.false.
    end type
    type graph_node
        character(:), allocatable :: key,id,page,module_name,label
        logical :: root=.false.
        integer, allocatable :: calls(:),callers(:)
    end type
contains
    subroutine connect(nodes,caller,callee)
        type(graph_node), intent(inout) :: nodes(:)
        integer, intent(in) :: caller,callee
        integer :: i
        ! Two local aliases can resolve to the same procedure. Keep the
        ! forward list unique and ordered for deterministic edge output.
        associate(a=>nodes(caller),b=>nodes(callee))
            if (.not.allocated(a%calls)) allocate(a%calls(0))
            do i=1,size(a%calls)
                if (a%calls(i)==callee) return
                if (nodes(a%calls(i))%key>b%key) exit
            end do
            a%calls=[a%calls(:i-1),callee,a%calls(i:)]
            if (.not.allocated(b%callers)) allocate(b%callers(0))
            b%callers=[b%callers,caller]
        end associate
    end subroutine

    subroutine export_graphs(nodes,dir,options,ok)
        type(graph_node), intent(in) :: nodes(:)
        character(*), intent(in) :: dir
        type(graph_options), intent(in) :: options
        logical, intent(out) :: ok
        integer, allocatable :: queue(:),distance(:),grouped(:)
        integer :: root,direction,head,tail,i,j,k,v,w,unit,status
        character(:), allocatable :: path,prefix,page,color,link
        logical :: reverse,dot
        ok=.false.
        if (options%format<1.or.options%format>size(graph_label)) return
        dot=options%format==graph_dot
        allocate(queue(size(nodes)),distance(size(nodes)),grouped(size(nodes)))
        distance=-1
        do root=1,size(nodes)
            if (.not.nodes(root)%root) cycle
            do direction=1,2
                reverse=direction==2
                if (reverse) then
                    if (.not.allocated(nodes(root)%callers)) cycle
                    prefix='callers-'
                else
                    if (.not.allocated(nodes(root)%calls)) cycle
                    prefix='callees-'
                end if
                tail=1
                queue(1)=root
                distance(root)=0
                head=1
                do while(head<=tail)
                    v=queue(head)
                    if (distance(v)==options%depth) exit
                    if (reverse) then
                        if (allocated(nodes(v)%callers)) call visit(nodes(v)%callers)
                    else
                        if (allocated(nodes(v)%calls)) call visit(nodes(v)%calls)
                    end if
                    head=head+1
                end do
                path=dir//'/'//prefix//nodes(root)%id//'.'//trim(graph_label(options%format))
                open(newunit=unit,file=path,status='replace',action='write',iostat=status)
                if (status/=0) then
                    write(error_unit,'(a)') 'Cannot open '//path
                    return
                end if
                if (dot) then
                    call emit('digraph calls {')
                    call emit('  graph [rankdir=LR, bgcolor="transparent"];')
                    call emit('  node [shape=box, style="rounded,filled", fontname="Helvetica"];')
                    call emit('  edge [color="#64748b"];')
                else
                    call emit('direction: right')
                end if
                grouped(:tail)=queue(:tail)
                call sort(grouped(:tail),.true.)
                page=''
                do i=1,tail
                    associate(node=>nodes(grouped(i)))
                        if (page/=node%page) then
                            if (i>1) call emit('  }')
                            page=node%page
                            if (dot) then
                                call emit('  subgraph "cluster_'//page//'" {')
                                call emit('    label="'//node%module_name//'";')
                                call emit('    color="#cbd5e1"; style="rounded"; fontname="Helvetica";')
                            else
                                call emit('  m_'//page//': "'//node%module_name//'" {')
                            end if
                        end if
                        color=merge('#bfdbfe','#f1f5f9',grouped(i)==root)
                        link=''
                        if (dot) then
                            if (options%html) link=', URL="'//page//'.html#'//node%id//'", target="_top"'
                            call emit('    "'//node%key//'" [label="'//node%label//'", fillcolor="'//color//'"'//link//'];')
                        else
                            if (options%html) link='; link: "'//page//'.html#'//node%id//'"'
                            call emit('    '//node%id//': "'//node%label//'" {style.fill: "'//color//'"'//link//'}')
                        end if
                    end associate
                end do
                call emit('  }')
                call sort(queue(:tail),.false.)
                do i=1,tail
                    v=queue(i)
                    if (.not.allocated(nodes(v)%calls)) cycle
                    do j=1,size(nodes(v)%calls)
                        w=nodes(v)%calls(j)
                        if (distance(w)<0) cycle
                        ! Boundary nodes are visible but not traversed.
                        k=merge(w,v,reverse)
                        if (distance(k)>=options%depth) cycle
                        if (dot) then
                            call emit('  "'//nodes(v)%key//'" -> "'//nodes(w)%key//'";')
                        else
                            call emit('m_'//nodes(v)%page//'.'//nodes(v)%id//' -> m_'//nodes(w)%page//'.'//nodes(w)%id)
                        end if
                    end do
                end do
                if (dot) call emit('}')
                close(unit,iostat=status)
                if (status/=0) then
                    write(error_unit,'(a)') 'Cannot close '//path
                    return
                end if
                distance(queue(:tail))=-1
            end do
        end do
        ok=.true.
    contains
        subroutine visit(neighbors)
            integer, intent(in) :: neighbors(:)
            integer :: h,dest
            do h=1,size(neighbors)
                dest=neighbors(h)
                if (distance(dest)>=0) cycle
                tail=tail+1
                queue(tail)=dest
                distance(dest)=distance(v)+1
            end do
        end subroutine

        subroutine sort(list,by_page)
            integer, intent(inout) :: list(:)
            logical, intent(in) :: by_page
            integer :: h,p,item
            do h=2,size(list)
                item=list(h)
                do p=h-1,1,-1
                    associate(a=>nodes(list(p)),b=>nodes(item))
                        if (by_page.and.a%page/=b%page) then
                            if (a%page<b%page) exit
                        else
                            if (a%key<b%key) exit
                        end if
                    end associate
                    list(p+1)=list(p)
                end do
                list(p+1)=item
            end do
        end subroutine

        subroutine emit(line)
            character(*), intent(in) :: line
            write(unit,'(a)',iostat=status) line
            if (status/=0) then
                write(error_unit,'(a)') 'Cannot write '//path
                call exit_status(2)
            end if
        end subroutine
    end subroutine
end module
