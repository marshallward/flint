! Translate structured control into the predicate prefixes used by effects.
! All statement numbers refer to the composed view, including headers.
module effect_controls
    use semantic_views, only: semantic_source
    use syntax, only: statement
    use control_syntax, only: control_header, read_control, loop_control, read_loop
    use concurrent_syntax, only: concurrent_header, read_concurrent
    use declarations, only: spelling, same_name
    use flint_statements, only: stmt_if, stmt_if_stmt, stmt_where, stmt_where_stmt, stmt_branch, stmt_guard, &
        stmt_select, stmt_do, stmt_block, stmt_associate, stmt_end_construct, stmt_declaration, stmt_data, &
        stmt_forall, stmt_forall_stmt
    use flint_roles, only: role_condition, role_mask
    use flint_effects, only: statement_effects, effect_workspace, effect_event, effect_control, gap_control, &
        condition_true, condition_false, mask_true, mask_false, loop_iteration, concurrent_iteration, selected_arm
    implicit none
    private
    public :: control_context, describe_control

    type predicate_prefix
        integer :: guard=0, depth=0
        logical :: masked=.false.
    end type
    type control_context
        private
        type(predicate_prefix) :: evaluation,action
        logical, public :: concurrent=.false., counted=.false., skip=.false.
    contains
        procedure :: apply
        procedure :: masked
    end type
contains
    subroutine describe_control(v,st,current,item,work,result,context,concurrent_controls)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:),item
        integer, intent(in) :: current
        type(effect_workspace), intent(inout) :: work
        type(statement_effects), intent(inout) :: result
        type(control_context), intent(out) :: context
        logical, optional, intent(in) :: concurrent_controls
        logical :: structured
        integer :: kind,p
        type(loop_control) :: loop
        type(control_header) :: header

        structured=.false.
        if (present(concurrent_controls)) structured=concurrent_controls
        call enclosing(v,st,current,result,work,context%evaluation,structured)
        context%action=context%evaluation
        kind=item%kind
        if (item%action/=0) then
            ! The condition itself is evaluated before the action's test holds.
            context%action%guard=current
            select case(kind)
            case(stmt_if_stmt)
                call result%add_control(current,current,condition_true)
            case(stmt_where_stmt)
                context%action%masked=.true.
                call result%add_control(current,current,mask_true)
            case default
                result%gaps=ior(result%gaps,gap_control)
            end select
            context%action%depth=result%ncontrols
            kind=item%action_kind
        end if
        select case(kind)
        case(stmt_declaration,stmt_data)
            ! Static initialization is independent of enclosing runtime guards.
            result%ncontrols=0
            context%action=predicate_prefix()
        case(stmt_if,stmt_where,stmt_associate)
            if (st(current)%closing==0) result%gaps=ior(result%gaps,gap_control)
        case(stmt_do)
            loop=read_loop(v,st(current)%code,v%stmt(current+1))
            context%concurrent=loop%concurrent/=0
            context%counted=loop%variable/=0
            if (.not.supported(v,st,current,loop,structured).or.st(current)%closing==0) &
                result%gaps=ior(result%gaps,gap_control)
        case(stmt_select,stmt_guard)
            header=read_control(v,kind,st(current)%code,v%stmt(current+1))
            if (.not.header%complete.or.(header%rule/=1143.and.header%rule/=1144)) result%gaps=ior(result%gaps,gap_control)
            ! CASE values are constant expressions, not runtime reads.
            context%skip=kind==stmt_guard.and.header%rule==1144
        case(stmt_forall,stmt_forall_stmt)
            result%gaps=ior(result%gaps,gap_control)
        case(stmt_end_construct)
            p=st(current)%parent
            select case(st(p)%kind)
            case(stmt_if,stmt_where,stmt_select)
                context%skip=.true.
            case(stmt_do)
                ! The opening owns ordinary loop increments, including CYCLE.
                loop=read_loop(v,st(p)%code,v%stmt(p+1))
                context%skip=supported(v,st,p,loop,structured)
            end select
        end select
    end subroutine

    logical function ordinary(loop)
        type(loop_control), intent(in) :: loop
        ordinary=loop%complete.and.loop%label==0.and.loop%concurrent==0
    end function

    ! Only consumers that distinguish unordered iterations can account
    ! for concurrent control. Private lifetimes and reductions still need
    ! separate treatment; do not discard their control gap.
    logical function supported(v,st,p,loop,structured) result(ok)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:)
        integer, intent(in) :: p
        type(loop_control), intent(in) :: loop
        logical, intent(in) :: structured
        type(concurrent_header) :: h
        type(loop_control) :: inner
        integer :: k,t
        ok=ordinary(loop)
        if (ok.or..not.structured.or.loop%concurrent==0.or.loop%label/=0) return
        if (st(p)%closing<=p.or..not.loop%complete) return
        call read_concurrent(v,p,st(p),h)
        if (.not.h%complete) return
        do k=1,size(h%locality)
            select case(spelling(v%text,v%lo,v%hi,h%locality(k)%keyword))
            case('shared')
                cycle
            case('local')
                ! Only a private induction variable whose counted loop
                ! occupies the entire concurrent body.
                t=h%locality(k)%names%first
                if (size(h%locality)/=1.or.t==0.or.t/=h%locality(k)%names%last) return
                if (st(p+1)%kind/=stmt_do.or.st(p+1)%closing/=st(p)%closing-1) return
                inner=read_loop(v,st(p+1)%code,v%stmt(p+2))
                if (.not.ordinary(inner).or.inner%variable==0) return
                if (.not.same_name(v%text,v%lo,v%hi,v%hash,t,inner%variable)) return
            case default
                return
            end select
        end do
        ok=.true.
    end function

    logical function masked(self)
        class(control_context), intent(in) :: self
        masked=self%action%masked
    end function

    subroutine apply(self,event,result,role,escape_mask)
        class(control_context), intent(in) :: self
        type(effect_event), intent(inout) :: event
        type(statement_effects), intent(in) :: result
        integer, intent(in) :: role
        logical, intent(in) :: escape_mask
        type(predicate_prefix) :: prefix
        prefix=self%action
        if (role==role_condition.or.role==role_mask) prefix=self%evaluation
        if (escape_mask.and.prefix%masked) then
            ! Non-elemental evaluation escapes WHERE masks but retains the
            ! surrounding loop and branch predicates.
            do while(prefix%depth>0)
                select case(result%controls(prefix%depth)%kind)
                case(mask_true,mask_false)
                    prefix%depth=prefix%depth-1
                case default
                    exit
                end select
            end do
            prefix%masked=.false.
            prefix%guard=0
            if (prefix%depth>0) prefix%guard=result%controls(prefix%depth)%statement
        end if
        event%guard=prefix%guard
        event%depth=prefix%depth
        event%masked=prefix%masked
    end subroutine

    ! Each branch header links to the previous arm, so an ELSE IF test
    ! includes the failed predicates preceding it.
    subroutine index_arms(v,st,work)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:)
        type(effect_workspace), intent(inout) :: work
        integer, allocatable :: active(:)
        integer :: n,i,p
        n=ubound(st,1)
        if (allocated(work%arm)) then
            if (size(work%arm)==n.and.work%snapshot%matches(v%snapshot)) return
            deallocate(work%arm)
        end if
        allocate(active(0:n),work%arm(n),source=0)
        do i=1,n
            p=st(i)%parent
            work%arm(i)=active(p)
            select case(st(i)%kind)
            case(stmt_branch,stmt_guard)
                if (p>0) active(p)=i
            end select
        end do
        work%snapshot=v%snapshot
    end subroutine

    subroutine enclosing(v,st,current,result,work,prefix,structured)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:)
        integer, intent(in) :: current
        type(statement_effects), intent(inout) :: result
        type(effect_workspace), intent(inout) :: work
        type(predicate_prefix), intent(out) :: prefix
        logical, intent(in) :: structured
        type(effect_control) :: temp
        type(control_header) :: header
        type(loop_control) :: loop
        integer :: child,p,arm,i,j,kind,scope
        result%ncontrols=0
        child=current
        scope=st(current)%scope
        do
            p=st(child)%parent
            if (p==0) exit
            kind=st(p)%kind
            if (p==scope.and.kind/=stmt_block) exit
            if (p>=child.or.st(p)%closing<child) then
                result%gaps=ior(result%gaps,gap_control)
                exit
            end if
            if (p==scope) scope=st(p)%scope
            if (child==current.and.st(child)%kind==stmt_end_construct) then
                child=p
                cycle
            end if
            select case(kind)
            case(stmt_if,stmt_where)
                call index_arms(v,st,work)
                call predicates()
            case(stmt_do)
                if (prefix%guard==0) prefix%guard=p
                loop=read_loop(v,st(p)%code,v%stmt(p+1))
                call result%add_control(p,p,merge(concurrent_iteration,loop_iteration,loop%concurrent/=0))
                if (ordinary(loop)) result%controls(result%ncontrols)%index_token=loop%variable
                if (.not.supported(v,st,p,loop,structured)) result%gaps=ior(result%gaps,gap_control)
            case(stmt_select)
                if (st(child)%kind/=stmt_guard) then
                    call index_arms(v,st,work)
                    arm=work%arm(child)
                    if (arm==0) then
                        result%gaps=ior(result%gaps,gap_control)
                    else
                        if (prefix%guard==0) prefix%guard=arm
                        call result%add_control(p,arm,selected_arm)
                        header=read_control(v,stmt_guard,st(arm)%code,v%stmt(arm+1))
                        if (.not.header%complete) result%gaps=ior(result%gaps,gap_control)
                    end if
                end if
            case(stmt_associate,stmt_block)
                ! A new name or local scope is not a predicate.
            case default
                result%gaps=ior(result%gaps,gap_control)
            end select
            child=p
        end do
        prefix%depth=result%ncontrols
        ! The parent walk is inside out; events need outermost first.
        do i=1,result%ncontrols/2
            j=result%ncontrols-i+1
            temp=result%controls(i)
            result%controls(i)=result%controls(j)
            result%controls(j)=temp
        end do
    contains
        subroutine predicates()
            logical :: mask,testing
            integer :: positive,negative
            mask=kind==stmt_where
            positive=merge(mask_true,condition_true,mask)
            negative=merge(mask_false,condition_false,mask)
            prefix%masked=prefix%masked.or.mask
            testing=st(child)%kind==stmt_branch
            arm=work%arm(child)
            if (prefix%guard==0) prefix%guard=merge(arm,p,arm/=0)
            do while(arm/=0)
                header=read_control(v,stmt_branch,st(arm)%code,v%stmt(arm+1))
                if (.not.header%complete.or.(testing.and.header%contents%first==0)) &
                    result%gaps=ior(result%gaps,gap_control)
                if (header%contents%first/=0) call result%add_control(p,arm,merge(negative,positive,testing))
                testing=.true.
                arm=work%arm(arm)
            end do
            header=read_control(v,kind,st(p)%code,v%stmt(p+1))
            if (.not.header%complete) result%gaps=ior(result%gaps,gap_control)
            call result%add_control(p,p,merge(negative,positive,testing))
        end subroutine
    end subroutine
end module effect_controls
