! Demand-driven reaching definitions for direct scalar reads. Action IDs
! distinguish the test and assignment of a single-line IF.
module reaching_definitions
    use control_flow, only: flow_graph, reachable
    use flint_semantics, only: semantic_index, statement_effects, effect_workspace, attribute_info
    use flint_effects, only: effect_subject, effect_read, effect_define, evidence_direct, phase_iteration
    use flint_effects, only: effect_allocate, effect_deallocate, effect_undefine
    use flint_effects, only: effect_shape, effect_presence, effect_allocation, effect_association, &
        effect_type, effect_length, effect_invoke, evidence_intrinsic
    use declared_types, only: attributes_known, is_constant, is_pointer, is_target, is_allocatable
    use flint_statements, only: stmt_assignment, stmt_do, stmt_continue, stmt_entry, stmt_if_stmt, &
        stmt_equivalence, stmt_common, stmt_volatile, stmt_asynchronous, stmt_function, stmt_subroutine, stmt_program
    use declarations, only: attr_volatile, attr_asynchronous, attr_pointer, attr_target, attr_allocatable, &
        attr_codimension, attr_bind, attr_dimension
    implicit none
    private
    public :: reaching_info, reaching_read, analyze_reaching

    type reaching_read
        integer :: action=0, token=0, declaration=0
        integer, allocatable :: definitions(:)
        logical :: entry=.false., unknown=.false.
    end type
    type reaching_info
        type(reaching_read), allocatable :: reads(:)
        integer, allocatable :: barriers(:)
    end type
    type limited_write
        integer :: scope=0
        integer, allocatable :: roots(:)
    end type
contains
    ! idx and g must use the same expanded token and statement numbering.
    subroutine analyze_reaching(idx,g,info,file_id)
        type(semantic_index), intent(inout) :: idx
        type(flow_graph), intent(in) :: g
        type(reaching_info), intent(out) :: info
        integer, optional, intent(in) :: file_id
        type(statement_effects) :: r
        type(effect_workspace) :: work
        type(reaching_read), allocatable :: reads(:),more(:)
        integer, allocatable :: pred(:),link(:),block(:),writer(:),stack(:),seen(:),found(:)
        integer, allocatable :: declaration(:),local_scope(:)
        type(limited_write), allocatable :: limited(:)
        logical, allocatable :: barrier(:)
        integer :: n,m,a,b,e,i,j,s,t,count,last,top
        logical :: unsafe

        if (allocated(g%problem)) return
        n=size(g%blocks)
        if (g%blocks(n)%kind=='unresolved'.and.g%blocks(n)%reach==reachable) return
        m=size(g%actions)
        allocate(pred(n),link(size(g%edges)),block(m),writer(m),seen(m),found(m),source=0)
        allocate(limited(m))
        allocate(declaration(size(idx%context%hash)),source=0)
        allocate(local_scope(size(declaration)),source=-1)
        allocate(stack(m),reads(16))
        allocate(barrier(m),source=.false.)
        do e=1,size(g%edges)
            if (g%blocks(g%edges(e)%source)%reach/=reachable) cycle
            b=g%edges(e)%target
            link(e)=pred(b)
            pred(b)=e
        end do
        unsafe=.false.
        do i=1,ubound(idx%items,1)
            associate(st=>idx%items(i))
                if (any(st%kind==[stmt_equivalence,stmt_common,stmt_volatile,stmt_asynchronous])) unsafe=.true.
                if (allocated(st%decl)) then
                    if (st%decl%has(attr_volatile).or.st%decl%has(attr_asynchronous)) unsafe=.true.
                    do j=1,size(st%decl%entities)
                        t=st%decl%entities(j)%tokens%first
                        if (t>0) declaration(t)=i
                    end do
                end if
            end associate
        end do
        count=0
        last=0
        do b=2,n
            if (g%blocks(b)%reach/=reachable.or.g%blocks(b)%first==0) cycle
            do a=g%blocks(b)%first,g%blocks(b)%last
                block(a)=b
                s=g%actions(a)%statement
                if (s/=last) call idx%statement_effects(s,r,work)
                last=s
                call collect()
            end do
        end do
        info%barriers=pack([(i,i=1,m)],barrier.or.limited%scope/=0)
        do i=1,count
            call trace(reads(i),i)
        end do
        info%reads=reads(:count)
    contains
        logical function direct_object(obj)
            type(effect_subject), intent(in) :: obj
            integer :: file,token
            direct_object=obj%root%declaration_token>0.and. &
                .not.obj%indirect.and.obj%alias==0.and.obj%storage_group==0.and.obj%image==0.and. &
                obj%locality==0.and.iand(obj%root%attributes,is_target+is_pointer)==0
            if (.not.direct_object.or.obj%root%object_slot==0) return
            ! Linked locals also carry a project identity. Token numbers
            ! alone cannot distinguish declarations in different files.
            direct_object=.false.
            if (.not.present(file_id).or..not.associated(idx%lookup)) return
            call idx%lookup%object_origin(obj%root%object_owner,obj%root%object_slot,file,token)
            direct_object=file==file_id.and.token==obj%root%declaration_token
        end function

        subroutine collect()
            integer :: j,kind,t,nroots,roots(r%count)
            kind=g%actions(a)%kind
            if (kind==stmt_continue.or.kind==stmt_entry) return
            nroots=0
            barrier(a)=r%gaps/=0
            if (kind/=stmt_if_stmt.and.r%allocation_gap_only) barrier(a)=.false.
            if (kind==stmt_if_stmt.and.r%condition_gaps>=0) barrier(a)=r%condition_gaps/=0
            do j=1,r%count
                associate(ev=>r%events(j))
                    ! A guarded event belongs to the taken action, even
                    ! if it has no token (e.g. an implicit call effect).
                    if (kind==stmt_if_stmt.and.ev%guard==s) cycle
                    if (any(ev%operation==[effect_shape,effect_presence,effect_allocation,effect_association, &
                        effect_type,effect_length])) cycle
                    if (ev%operation==effect_invoke.and.ev%evidence==evidence_intrinsic) cycle
                    if (ev%subject==0) then
                        barrier(a)=.true.
                        cycle
                    end if
                    associate(obj=>r%subjects(ev%subject))
                        if (obj%token<g%actions(a)%first.or.obj%token>g%actions(a)%last) then
                            if (idx%items(s)%kind/=stmt_if_stmt.or.obj%token==0) barrier(a)=.true.
                            cycle
                        end if
                        ! The DO header represents both initialization and increment.
                        if (kind==stmt_do.and.ev%phase==phase_iteration) cycle
                        t=obj%root%declaration_token
                        if (obj%intrinsic_allocatable.and.any(ev%operation==[effect_allocate,effect_deallocate, &
                            effect_define,effect_undefine])) then
                            ! A single statement can allocate several objects.
                            ! Reallocation on assignment emits several events
                            ! for the same destination.
                            if (.not.direct_object(obj).or.ev%masked) then
                                barrier(a)=.true.
                            else if (.not.any(roots(:nroots)==t)) then
                                nroots=nroots+1
                                roots(nroots)=t
                            end if
                            cycle
                        end if
                        if (ev%operation/=effect_read.and.ev%operation/=effect_define) then
                            barrier(a)=.true.
                            cycle
                        end if
                        if (iand(obj%root%attributes,is_constant)/=0) cycle
                        if (.not.direct_object(obj).or.ev%evidence/=evidence_direct.or.ev%possible.or.ev%masked) then
                            if (ev%operation==effect_define) barrier(a)=.true.
                            cycle
                        end if
                        if (obj%selected.or.obj%rank/=0.or.iand(obj%root%attributes,is_allocatable)/=0) then
                            if (ev%operation/=effect_define) cycle
                            ! Preserve the root of a direct array or component
                            ! assignment, without treating it as a whole write.
                            if (kind==stmt_assignment.and.nroots==0.and. &
                                (obj%selected.or.obj%rank>0).and.obj%rank>=0.and. &
                                iand(obj%root%attributes,attributes_known)/=0) then
                                nroots=1
                                roots(1)=t
                            else
                                barrier(a)=.true.
                            end if
                            cycle
                        end if
                        if (ev%operation==effect_define) then
                            if ((kind==stmt_assignment.or.kind==stmt_do).and.writer(a)==0) then
                                writer(a)=t
                            else
                                barrier(a)=.true.
                            end if
                        else
                            if (count==size(reads)) then
                                allocate(more(2*count))
                                more(:count)=reads
                                call move_alloc(more,reads)
                            end if
                            count=count+1
                            reads(count)%action=a
                            reads(count)%token=obj%token
                            reads(count)%declaration=t
                        end if
                    end associate
                end associate
            end do
            if (kind/=stmt_if_stmt.and..not.barrier(a)) call limit_writes(roots(:nroots))
        end subroutine

        subroutine limit_writes(roots)
            integer, intent(in) :: roots(:)
            integer :: k,d,scope
            if (size(roots)==0) then
                barrier(a)=r%allocation_gap_only
                return
            end if
            barrier(a)=.true.
            scope=idx%items(s)%scope
            if (scope==0) return
            do k=1,size(roots)
                d=declaration(roots(k))
                if (d==0) return
                if (idx%items(d)%scope/=scope) return
            end do
            limited(a)%scope=scope
            limited(a)%roots=roots
            barrier(a)=.false.
        end subroutine

        ! Unequal tokens alone do not rule out argument or storage
        ! association. Require an independent local in this procedure,
        ! including evidence from separate attribute statements and ENTRY.
        logical function uncertain(k,token) result(answer)
            integer, intent(in) :: k,token
            answer=barrier(k)
            if (answer.or.limited(k)%scope==0) return
            answer=.true.
            if (unsafe.or.any(limited(k)%roots==token)) return
            if (local_scope(token)<0) local_scope(token)=independent_scope(token)
            answer=local_scope(token)/=limited(k)%scope
        end function

        integer function independent_scope(token) result(scope)
            integer, intent(in) :: token
            type(attribute_info) :: attrs
            integer :: d,owner,k
            scope=0
            d=declaration(token)
            if (d==0) return
            owner=idx%items(d)%scope
            if (.not.any(idx%items(owner)%kind==[stmt_function,stmt_subroutine,stmt_program])) return
            do k=1,size(idx%items(d)%decl%entities)
                if (idx%items(d)%decl%entities(k)%tokens%first/=token) cycle
                attrs=idx%attributes(d,k)
                if (attrs%name/=token.or.attrs%incomplete.or.attrs%dummy/=0.or.attrs%result_name/=0) return
                if (attrs%common_object/=0.or.attrs%blank_common) return
                if (attrs%saved.and..not.attrs%scope_save) return
                if (any(attrs%first([attr_pointer,attr_target,attr_allocatable,attr_codimension, &
                    attr_bind,attr_dimension])/=0)) return
                scope=owner
                return
            end do
        end function

        ! Start BEFORE the read's action. A loop can lead back to the
        ! very same assignment, this time on the preceding iteration.
        subroutine trace(read,id)
            type(reaching_read), intent(inout) :: read
            integer, intent(in) :: id
            integer :: k
            top=0
            read%unknown=unsafe.or.uncertain(read%action,read%declaration)
            call predecessors(read,id,read%action,.true.)
            do while(top>0)
                k=stack(top)
                top=top-1
                if (writer(k)==read%declaration) then
                    found(k)=id
                    ! A definite intrinsic assignment replaces its old
                    ! destination even if evaluating the RHS has gaps.
                    cycle
                end if
                if (uncertain(k,read%declaration)) read%unknown=.true.
                call predecessors(read,id,k,.false.)
            end do
            read%definitions=pack([(k,k=1,m)],found==id)
        end subroutine

        subroutine predecessors(read,id,action,initial)
            type(reaching_read), intent(inout) :: read
            integer, intent(in) :: id,action
            logical, intent(in) :: initial
            integer :: owner,edge,p
            owner=block(action)
            if (action>g%blocks(owner)%first) then
                call push(action-1,id)
                return
            end if
            edge=pred(owner)
            do while(edge/=0)
                ! Counted DO bounds are evaluated on entry only. WHILE
                ! tests, in contrast, read again on every iteration.
                if (initial.and.g%actions(action)%kind==stmt_do.and.writer(action)/=0) then
                    if (g%edges(edge)%kind=='back'.or.g%edges(edge)%kind=='cycle') then
                        edge=link(edge)
                        cycle
                    end if
                end if
                p=g%edges(edge)%source
                if (p==1) then
                    read%entry=.true.
                else
                    call push(g%blocks(p)%last,id)
                end if
                edge=link(edge)
            end do
        end subroutine

        subroutine push(action,id)
            integer, intent(in) :: action,id
            if (seen(action)==id) return
            seen(action)=id
            top=top+1
            stack(top)=action
        end subroutine
    end subroutine
end module reaching_definitions
