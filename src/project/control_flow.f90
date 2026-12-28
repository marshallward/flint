! Intraprocedural, structural flow. No symbol table or effect analysis is
! required. First connect individual actions, then coalesce straight runs.
module control_flow
    use semantic_views, only: semantic_source
    use macro_records, only: snapshot_id, initial_snapshot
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
    public :: flow_graph, flow_origin, flow_successors, build_flow
    integer, parameter, public :: unknown_reach=0, reachable=1, unreachable=2

    type flow_action
        integer :: statement=0, kind=0, first=0, last=0
    end type
    type basic_block
        character(10) :: kind='block'
        integer :: first=0,last=0
        integer :: reach=unknown_reach
    end type
    type flow_edge
        integer :: source,target
        character(16) :: kind
    end type
    ! Statement and token numbers belong to one expanded source.
    ! Action numbers restart for each procedure in that source.
    type flow_origin
        type(snapshot_id) :: snapshot=initial_snapshot
        integer :: first=0,last=0,closing=0
    contains
        procedure :: matches
    end type
    type flow_graph
        type(flow_action), allocatable :: actions(:)
        type(basic_block), allocatable :: blocks(:)
        type(flow_edge), allocatable :: edges(:)
        character(:), allocatable :: problem
        type(flow_origin) :: origin
    contains
        procedure :: analyze
    end type
    ! Optional index for forward searches. Actions in unreachable
    ! blocks have no owner. Edge IDs preserve branch and latch kinds.
    type flow_successors
        integer, allocatable :: owner(:), first(:), next(:)
    contains
        procedure :: build => index_successors
    end type
contains
    subroutine index_successors(self,g)
        class(flow_successors), intent(out) :: self
        type(flow_graph), intent(in) :: g
        integer :: b,e
        allocate(self%owner(size(g%actions)),self%first(size(g%blocks)),source=0)
        allocate(self%next(size(g%edges)))
        do b=2,size(g%blocks)
            associate(bb=>g%blocks(b))
                if (bb%reach==reachable.and.bb%first>0) self%owner(bb%first:bb%last)=b
            end associate
        end do
        do e=1,size(g%edges)
            b=g%edges(e)%source
            self%next(e)=self%first(b)
            self%first(b)=e
        end do
    end subroutine

    pure logical function matches(self,other)
        class(flow_origin), intent(in) :: self
        type(flow_origin), intent(in) :: other
        matches=self%snapshot%matches(other%snapshot).and.self%first==other%first.and. &
            self%last==other%last.and.self%closing==other%closing
    end function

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

        g%origin=flow_origin(v%snapshot,first,last,closing)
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
        ! Action 1 is reserved for entry. Discard unused capacity so the
        ! block partition can be checked against the actual action count.
        g%actions=g%actions(:n)
        call coalesce(g,edges(:m),finish,unknown)
        if (.not.allocated(g%problem)) call g%analyze()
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
            if (j<1.or.j>=finish.or.k<2.or.k>unknown) then
                g%problem='invalid action edge before block construction'
                return
            end if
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

    ! Validate even disconnected blocks. Alternate ENTRY points have edges
    ! from the same synthetic entry, and loops need not reach the exit.
    subroutine analyze(self)
        class(flow_graph), intent(inout) :: self
        integer, allocatable :: head(:),link(:),queue(:)
        integer :: n,finish,i,j,k,first,last,cursor,tail
        if (allocated(self%problem)) deallocate(self%problem)
        if (allocated(self%blocks)) self%blocks%reach=unknown_reach
        if (.not.allocated(self%blocks).or..not.allocated(self%actions).or..not.allocated(self%edges)) then
            self%problem='missing graph storage'
            return
        end if
        n=size(self%blocks)
        if (n<2) then
            self%problem='missing entry or exit'
            return
        end if
        finish=n
        if (self%blocks(n)%kind=='unresolved') finish=n-1
        if (self%blocks(1)%kind/='entry'.or.self%blocks(finish)%kind/='exit') then
            self%problem='invalid entry or exit'
            return
        end if
        first=2
        do i=1,n
            associate(b=>self%blocks(i))
                if (i==1.or.i>=finish) then
                    if (b%first/=0.or.b%last/=0) then
                        self%problem='synthetic block contains actions'
                        return
                    end if
                    cycle
                end if
                if (b%kind/='block'.or.b%first/=first.or.b%last<first.or.b%last>size(self%actions)) then
                    self%problem='invalid basic block partition'
                    return
                end if
                do j=first,b%last
                    associate(a=>self%actions(j))
                        if (a%statement<1.or.a%first<1.or.a%last<a%first.or.a%first<=self%actions(j-1)%last) then
                            self%problem='invalid or overlapping action range'
                            return
                        end if
                    end associate
                end do
                first=b%last+1
            end associate
        end do
        if (first/=size(self%actions)+1) then
            self%problem='actions outside basic blocks'
            return
        end if
        allocate(head(n),link(size(self%edges)),queue(n),source=0)
        do i=1,size(self%edges)
            j=self%edges(i)%source
            k=self%edges(i)%target
            if (j<1.or.j>=finish.or.k<2.or.k>n) then
                self%problem='invalid edge endpoint'
                return
            end if
            link(i)=head(j)
            head(j)=i
        end do
        do i=1,finish-1
            if (.not.valid_successors(i)) then
                self%problem='inconsistent successors for block '//block_id(i)
                return
            end if
        end do

        cursor=1
        tail=1
        queue(1)=1
        self%blocks(1)%reach=reachable
        do while(cursor<=tail)
            j=head(queue(cursor))
            cursor=cursor+1
            do while(j/=0)
                k=self%edges(j)%target
                if (self%blocks(k)%reach/=reachable) then
                    self%blocks(k)%reach=reachable
                    tail=tail+1
                    queue(tail)=k
                end if
                j=link(j)
            end do
        end do
        ! Only a reachable unresolved transfer can hide a path to the
        ! unvisited blocks. Leave those unknown in that case.
        if (finish<n.and.self%blocks(n)%reach==reachable) return
        where(self%blocks%reach==unknown_reach) self%blocks%reach=unreachable
    contains
        function block_id(id) result(text)
            integer, intent(in) :: id
            character(:), allocatable :: text
            character(24) :: buffer
            write(buffer,'(i0)') id
            text=trim(buffer)
        end function

        logical function valid_successors(id) result(valid)
            integer, intent(in) :: id
            integer :: e,kind,total
            valid=.false.
            total=0
            e=head(id)
            do while(e/=0)
                total=total+1
                e=link(e)
            end do
            if (total==0) return
            if (id==1) then
                valid=degree(id,'entry')==1.and.degree(id,'alternate-entry')==total-1
                return
            end if
            kind=self%actions(self%blocks(id)%last)%kind
            select case(kind)
            case(stmt_if,stmt_if_stmt,stmt_branch)
                valid=total==2.and.degree(id,'true')==1.and.degree(id,'false')==1
                if (kind==stmt_branch.and.total==1) valid=degree(id,'next')==1
            case(stmt_do)
                valid=total<=2.and.degree(id,'body')==1.and.degree(id,'done')==total-1
            case(stmt_select)
                valid=degree(id,'default')+degree(id,'no-match')==1.and.degree(id,'case')==total-1
            case(stmt_goto)
                valid=total==1.and.degree(id,'goto')==1
                if (total>1) valid=degree(id,'out-of-range')==1.and.degree(id,'computed')==total-1
            case(stmt_arithmetic_if)
                valid=total==3.and.degree(id,'negative')==1.and.degree(id,'positive')==1.and.degree(id,'zero')==1
            case(stmt_return,stmt_stop,stmt_error_stop,stmt_fail_image)
                valid=total==1.and.self%edges(head(id))%target==finish.and. &
                    degree(id,merge('return','stop  ',kind==stmt_return))==1
            case(stmt_exit,stmt_cycle)
                valid=total==1.and.degree(id,merge('exit ','cycle',kind==stmt_exit))==1
            case default
                if (kind==stmt_call) total=total-degree(id,'alternate')
                if (kind>=stmt_read.and.kind<=stmt_endfile) total=total-degree(id,'err')-degree(id,'end')-degree(id,'eor')
                valid=total==1.and.degree(id,'next')+degree(id,'back')==1
            end select
        end function

        integer function degree(id,label) result(number)
            integer, intent(in) :: id
            character(*), intent(in) :: label
            integer :: e
            number=0
            e=head(id)
            do while(e/=0)
                if (self%edges(e)%kind==label) number=number+1
                e=link(e)
            end do
        end function
    end subroutine
end module control_flow
