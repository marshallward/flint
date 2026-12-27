! Intraprocedural, structural flow. No symbol table or effect analysis is
! required. First connect individual actions, then coalesce straight runs.
module control_flow
    use semantic_views, only: semantic_source
    use syntax, only: statement
    use token_syntax, only: token_word
    use scope_syntax, only: construct_link, read_link
    use control_syntax, only: control_header, read_control, loop_control, read_loop, goto_spec, read_goto
    use action_syntax, only: call_spec, actual_arg, read_call, next_actual
    use io_syntax, only: io_statement, io_control, read_io
    use flint_statements, only: stmt_if, stmt_if_stmt, stmt_branch, stmt_do, stmt_select, stmt_guard, &
        stmt_where, stmt_cycle, stmt_exit, stmt_return, stmt_stop, stmt_error_stop, stmt_fail_image, &
        stmt_goto, stmt_arithmetic_if, stmt_call, stmt_read, stmt_endfile, stmt_interface, stmt_type, stmt_entry
    implicit none
    private
    public :: flow_graph, build_flow

    type flow_action
        integer :: statement=0, kind=0, first=0, last=0
    end type
    type basic_block
        character(10) :: kind='block'
        integer :: first=0,last=0
    end type
    type flow_edge
        integer :: source,target
        character(16) :: kind
    end type
    type flow_graph
        type(flow_action), allocatable :: actions(:)
        type(basic_block), allocatable :: blocks(:)
        type(flow_edge), allocatable :: edges(:)
    end type
contains
    subroutine build_flow(v,st,first,last,closing,g)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:)
        integer, intent(in) :: first,last,closing
        type(flow_graph), intent(out) :: g
        integer, allocatable :: point(:),arm(:),latch(:),following(:)
        type(flow_edge), allocatable :: edges(:),more(:)
        integer :: n,m,s,p,i,j,a,b,finish,unknown,next,kind,dest
        type(construct_link) :: link
        type(loop_control) :: loop
        type(control_header) :: header
        logical :: fallback

        allocate(point(0:closing),arm(0:closing),latch(0:closing),following(0:closing),source=0)
        allocate(g%actions(2*(last-first+1)+3))
        n=1 ! synthetic entry
        s=first
        do while(s<=last)
            if (st(s)%kind==stmt_interface.or.st(s)%kind==stmt_type) then
                s=max(s,st(s)%closing)+1
                cycle
            end if
            if (st(s)%may_execute.and.st(s)%code<=v%stmt(s+1)) then
                n=n+1
                point(s)=n
                g%actions(n)=flow_action(s,st(s)%kind,v%stmt(s)+1,v%stmt(s+1))
                if (st(s)%kind==stmt_if_stmt.and.st(s)%action/=0) then
                    g%actions(n)%last=st(s)%action-1
                    n=n+1
                    g%actions(n)=flow_action(s,st(s)%action_kind,st(s)%action,v%stmt(s+1))
                end if
                if (st(s)%kind==stmt_do.and.st(s)%closing>0) latch(st(s)%closing)=s
            end if
            s=s+1
        end do
        finish=n+1
        unknown=n+2
        point(closing)=finish
        allocate(edges(2*n+4))
        m=0
        ! Link sibling arms backwards. Normal completion of an arm goes
        ! directly to the join, never into its sibling's test or body.
        next=finish
        do s=last,first,-1
            following(s)=next
            if (point(s)==0) cycle
            next=point(s)
            if (st(s)%kind/=stmt_branch.and.st(s)%kind/=stmt_guard) cycle
            p=st(s)%parent
            ! WHERE masks act on elements. The scalar flow visits all arms.
            if (st(p)%kind==stmt_where) cycle
            arm(s)=arm(p)
            arm(p)=s
            next=point(st(p)%closing)
        end do
        i=1
        call edge(next,'entry')
        do i=2,n
            s=g%actions(i)%statement
            kind=g%actions(i)%kind
            a=st(s)%code
            if (i/=point(s)) a=st(s)%action
            b=v%stmt(s+1)
            p=st(s)%parent
            next=following(s)
            if (latch(s)>0) next=point(latch(s))
            select case(kind)
            case(stmt_if_stmt)
                call edge(merge(i+1,0,st(s)%action/=0),'true')
                call edge(next,'false')
            case(stmt_if,stmt_branch)
                if (kind==stmt_branch.and.st(p)%kind==stmt_where) then
                    call edge(next,'next')
                    cycle
                end if
                header=read_control(v,kind,a,b)
                if (header%contents%first==0.and.kind==stmt_branch) then
                    call edge(next,'next')
                else
                    j=s
                    if (kind==stmt_branch) j=p
                    dest=point(st(j)%closing)
                    if (arm(s)/=0) dest=point(arm(s))
                    call edge(next,'true')
                    call edge(dest,'false')
                end if
            case(stmt_select)
                fallback=.false.
                j=arm(s)
                do while(j/=0)
                    header=read_control(v,stmt_guard,st(j)%code,v%stmt(j+1))
                    if (header%contents%first==0) then
                        fallback=.true.
                        call edge(point(j),'default')
                    else
                        call edge(point(j),'case')
                    end if
                    j=arm(j)
                end do
                if (.not.fallback) call edge(point(st(s)%closing),'no-match')
            case(stmt_do)
                loop=read_loop(v,a,b)
                call edge(next,'body')
                if (.not.loop%complete.or.st(s)%closing==0) then
                    call edge(0,'done')
                else if (loop%variable/=0.or.loop%condition%first/=0.or.loop%concurrent/=0) then
                    call edge(after_construct(s),'done')
                end if
            case(stmt_cycle,stmt_exit)
                call read_link(v,st,s,link)
                if (.not.link%matches.or.link%target==0) then
                    call edge(0,merge('cycle','exit ',kind==stmt_cycle))
                else if (kind==stmt_cycle) then
                    call edge(point(link%target),'cycle')
                else
                    call edge(after_construct(link%target),'exit')
                end if
            case(stmt_return)
                call edge(finish,'return')
            case(stmt_stop,stmt_error_stop,stmt_fail_image)
                call edge(finish,'stop')
            case(stmt_goto)
                call jump_edges()
            case(stmt_arithmetic_if)
                call edge(label_target(b-4),'negative')
                call edge(label_target(b-2),'zero')
                call edge(label_target(b),'positive')
            case default
                if (kind>=stmt_read.and.kind<=stmt_endfile) call io_edges()
                if (kind==stmt_call) call call_edges()
                if (kind==stmt_entry) call add(1,i,'alternate-entry')
                if (latch(s)>0) then
                    call edge(next,'back')
                else
                    call edge(next,'next')
                end if
            end select
        end do
        call coalesce(g,edges(:m),finish,unknown)
    contains
        integer function after_construct(opening) result(target)
            integer, intent(in) :: opening
            integer :: end_stmt,parent
            end_stmt=st(opening)%closing
            target=following(end_stmt)
            ! Nested labelled DO loops can share their terminal statement.
            parent=st(opening)%parent
            if (st(parent)%kind==stmt_do.and.st(parent)%closing==end_stmt) target=point(parent)
        end function

        subroutine edge(target,label)
            integer, intent(in) :: target
            character(*), intent(in) :: label
            call add(i,target,label)
        end subroutine

        subroutine add(origin,target,label)
            integer, intent(in) :: origin,target
            character(*), intent(in) :: label
            if (m==size(edges)) then
                allocate(more(2*m))
                more(:m)=edges
                call move_alloc(more,edges)
            end if
            m=m+1
            edges(m)=flow_edge(origin,merge(target,unknown,target>0),label)
        end subroutine

        integer function label_target(token) result(target)
            integer, intent(in) :: token
            integer :: q,wanted
            target=0
            if (token<a.or.token>b) return
            wanted=label_number(token)
            if (wanted==0) return
            do q=first,closing
                if (point(q)==0.or.v%stmt(q)==v%stmt(q+1)) cycle
                if (label_number(v%stmt(q)+1)/=wanted) cycle
                if (target/=0) then
                    target=0
                    return
                end if
                target=point(q)
            end do
        end function

        integer function label_number(token) result(value)
            integer, intent(in) :: token
            integer :: q
            value=0
            associate(digits=>v%text(v%lo(token)+1:v%hi(token)))
                if (size(digits)>5.or.any(digits<'0'.or.digits>'9')) return
                do q=1,size(digits)
                    value=10*value+iachar(digits(q))-iachar('0')
                end do
            end associate
        end function

        subroutine jump_edges()
            type(goto_spec) :: jump
            integer :: t
            jump=read_goto(v,a,b)
            if (.not.jump%complete.or.jump%variable/=0) then
                call edge(0,'goto')
            else if (jump%index%first/=0) then
                do t=jump%labels%first,jump%labels%last,2
                    call edge(label_target(t),'computed')
                end do
                call edge(next,'out-of-range')
            else
                call edge(label_target(jump%labels%first),'goto')
            end if
        end subroutine

        subroutine io_edges()
            type(io_statement) :: io
            type(io_control) :: control
            io=read_io(v,kind,a,b)
            do while(io%next(v,control))
                if (control%expression) cycle
                select case(token_word(v,control%tokens%first,b))
                case('err','end','eor')
                    call edge(label_target(control%value%first),trim(token_word(v,control%tokens%first,b)))
                end select
            end do
        end subroutine

        subroutine call_edges()
            type(call_spec) :: spec
            type(actual_arg) :: arg
            integer :: k
            spec=read_call(v,a,b)
            k=spec%arguments%first
            if (k==0) return
            do while(next_actual(v,k,spec%arguments%last,arg))
                if (arg%alternate) call edge(label_target(arg%value%last),'alternate')
            end do
        end subroutine
    end subroutine

    ! Only merge a fall-through with a unique predecessor and successor.
    ! Keep synthetic endpoints and all explicit transfers, even self-loops.
    subroutine coalesce(g,edges,finish,unknown)
        type(flow_graph), intent(inout) :: g
        type(flow_edge), intent(in) :: edges(:)
        integer, intent(in) :: finish,unknown
        integer, allocatable :: incoming(:),outgoing(:),block(:)
        logical, allocatable :: join(:)
        integer :: i,j,k,n
        allocate(incoming(unknown),outgoing(unknown),block(unknown),source=0)
        allocate(join(unknown),source=.false.)
        do i=1,size(edges)
            j=edges(i)%source
            k=edges(i)%target
            incoming(k)=incoming(k)+1
            outgoing(j)=outgoing(j)+1
            if (edges(i)%kind=='next'.and.k==j+1.and.k<finish) join(k)=.true.
        end do
        n=finish
        if (incoming(unknown)>0) n=unknown
        block(1)=1
        do i=2,n
            join(i)=join(i).and.incoming(i)==1.and.outgoing(i-1)==1
            block(i)=block(i-1)+merge(0,1,join(i))
        end do
        allocate(g%blocks(block(n)),g%edges(size(edges)-count(join)))
        g%blocks(1)%kind='entry'
        g%blocks(block(finish))%kind='exit'
        if (n==unknown) g%blocks(block(n))%kind='unresolved'
        do i=2,finish-1
            if (.not.join(i)) g%blocks(block(i))%first=i
            g%blocks(block(i))%last=i
        end do
        j=0
        do i=1,size(edges)
            if (edges(i)%kind=='next'.and.join(edges(i)%target)) cycle
            j=j+1
            g%edges(j)=flow_edge(block(edges(i)%source),block(edges(i)%target),edges(i)%kind)
        end do
    end subroutine
end module control_flow
