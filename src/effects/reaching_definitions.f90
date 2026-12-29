! Demand-driven reaching definitions and write ordering. Action IDs
! distinguish the test and assignment of a single-line IF.
module reaching_definitions
    use control_flow, only: flow_graph, flow_origin, reachable
    use flint_semantics, only: semantic_index, statement_effects, effect_workspace, attribute_info
    use flint_semantics, only: procedure_interface, arguments_valid
    use flint_effects, only: gap_body, gap_alias, evidence_interface, select_index, select_component, select_indirect
    use declared_types, only: intent_in, intent_out, intent_inout, is_optional, is_procedure, derived, unknown
    use flint_effects, only: effect_subject, effect_read, effect_define, evidence_direct, phase_iteration
    use flint_effects, only: concurrent_iteration, locality_shared, effect_ieee
    use flint_effects, only: locality_local, phase_iteration_end, effect_event
    use flint_roles, only: role_loop_variable
    use flint_effects, only: effect_allocate, effect_deallocate, effect_undefine
    use flint_effects, only: effect_shape, effect_presence, effect_allocation, effect_association, &
        effect_type, effect_length, effect_invoke, evidence_intrinsic
    use declared_types, only: attributes_known, is_constant, is_pointer, is_target, is_allocatable
    use flint_statements, only: stmt_assignment, stmt_do, stmt_continue, stmt_entry, stmt_if_stmt, &
        stmt_equivalence, stmt_common, stmt_volatile, stmt_asynchronous, stmt_function, stmt_subroutine, stmt_program
    use declarations, only: attr_volatile, attr_asynchronous, attr_pointer, attr_target, attr_allocatable, &
        attr_codimension, attr_bind, attr_dimension, same_name
    implicit none
    private
    public :: reaching_info, reaching_read, reaching_write, analyze_reaching

    ! A combined query can consume the same evidence before the scratch
    ! result is reused. A split IF visits both actions with one result.
    type, abstract, public :: action_visitor
    contains
        procedure(visit_action), deferred :: visit
    end type
    abstract interface
        subroutine visit_action(self,idx,g,a,r,file_id)
            import action_visitor,semantic_index,flow_graph,statement_effects
            class(action_visitor), intent(inout) :: self
            type(semantic_index), intent(in) :: idx
            type(flow_graph), intent(in) :: g
            integer, intent(in) :: a
            type(statement_effects), intent(in) :: r
            integer, optional, intent(in) :: file_id
        end subroutine
    end interface

    type reaching_read
        integer :: action=0, token=0, declaration=0
        ! Outermost enclosing loop verified free of writes to this local.
        integer :: invariant_opening=0
        integer, allocatable :: definitions(:)
        logical :: entry=.false., unknown=.false.
    end type
    type reaching_write
        integer :: action=0, token=0, declaration=0
        integer :: reset_opening=0
        ! Earlier writer action IDs and indices into reaching_info%reads.
        integer, allocatable :: definitions(:), reads(:)
        logical :: unknown=.false., reads_unknown=.false.
        logical :: independent_local=.false.
    end type
    type, public :: pointer_store
        integer :: opening=0, token=0
        integer, allocatable :: indices(:)
    end type
    type reaching_info
        type(reaching_read), allocatable :: reads(:)
        type(reaching_write), allocatable :: writes(:)
        integer, allocatable :: barriers(:)
        ! Every definition at this action is an independent local element
        ! or a counted DO index. Unreachable actions are neutral.
        logical, allocatable :: local_writes(:)
        type(pointer_store), allocatable :: stores(:)
        type(flow_origin) :: origin
    end type
    type limited_write
        integer :: scope=0
        integer, allocatable :: roots(:)
    end type
contains
    ! idx and g must use the same expanded token and statement numbering.
    subroutine analyze_reaching(idx,g,info,file_id,include_writes,visitor)
        type(semantic_index), intent(inout) :: idx
        type(flow_graph), intent(in) :: g
        type(reaching_info), intent(out) :: info
        integer, optional, intent(in) :: file_id
        logical, optional, intent(in) :: include_writes
        class(action_visitor), optional, intent(inout) :: visitor
        type(statement_effects) :: r
        type(effect_workspace) :: work
        type(reaching_read), allocatable :: reads(:),more(:)
        integer, allocatable :: pred(:),link(:),block(:),writer(:),stack(:),seen(:),found(:)
        integer, allocatable :: declaration(:),local_scope(:),write_token(:),first_read(:),last_read(:),used(:)
        integer, allocatable :: header(:),array_scope(:)
        type(limited_write), allocatable :: limited(:)
        logical, allocatable :: barrier(:),call_gap(:),local_header(:)
        integer :: n,m,a,b,e,i,j,s,t,nreads,last,top
        logical :: unsafe,entry

        if (allocated(g%problem)) return
        if (.not.g%origin%snapshot%matches(idx%context%snapshot)) return
        info%origin=g%origin
        n=size(g%blocks)
        if (g%blocks(n)%kind=='unresolved'.and.g%blocks(n)%reach==reachable) return
        m=size(g%actions)
        allocate(pred(n),link(size(g%edges)),block(m),writer(m),seen(m),found(m),source=0)
        allocate(limited(m))
        allocate(write_token(m),first_read(m),last_read(m),source=0)
        allocate(header(ubound(idx%items,1)),source=0)
        allocate(declaration(size(idx%context%hash)),source=0)
        allocate(local_scope(size(declaration)),array_scope(size(declaration)),source=-1)
        allocate(stack(m),reads(16))
        allocate(barrier(m),call_gap(m),local_header(m),source=.false.)
        allocate(info%stores(m))
        allocate(info%local_writes(m),source=.true.)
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
        nreads=0
        last=0
        do b=2,n
            if (g%blocks(b)%reach/=reachable.or.g%blocks(b)%first==0) cycle
            do a=g%blocks(b)%first,g%blocks(b)%last
                block(a)=b
                s=g%actions(a)%statement
                if (s/=last) call idx%statement_effects(s,r,work,concurrent_controls=.true.)
                last=s
                if (g%actions(a)%kind==stmt_do) header(s)=a
                first_read(a)=nreads+1
                call collect()
                info%local_writes(a)=only_local_writes()
                if (.not.unsafe.and.g%actions(a)%kind==stmt_do.and.info%local_writes(a)) then
                    local_header(a)=independent_inputs(0)
                end if
                if (barrier(a).and.r%storage_gaps(.false.)==gap_alias) then
                    if (idx%items(s)%kind==stmt_assignment.and..not.unsafe) call check_store(info%stores(a))
                end if
                if ((info%local_writes(a).or.info%stores(a)%opening>0).and.barrier(a).and. &
                    r%storage_gaps(.false.)==gap_alias) then
                    ! Neither an indirect read nor an isolated pointer store
                    ! can redefine an independent local scalar.
                    ! Retain a barrier for potentially associated storage.
                    limited(a)%scope=idx%items(s)%scope
                    if (limited(a)%scope/=0) then
                        allocate(limited(a)%roots(0))
                        barrier(a)=.false.
                    end if
                end if
                last_read(a)=nreads
                if (present(visitor)) call visitor%visit(idx,g,a,r,file_id)
            end do
        end do
        info%barriers=pack([(i,i=1,m)],barrier.or.limited%scope/=0.or.call_gap)
        do i=1,nreads
            associate(rdr=>reads(i))
                call trace(rdr%action,rdr%declaration,i,rdr%definitions,rdr%entry,rdr%unknown)
                ! A known definition can still change between successive
                ! evaluations of an inner loop's lower bound.
                if (rdr%unknown.or.g%actions(rdr%action)%kind==stmt_do) then
                    s=enclosing(g%actions(rdr%action)%statement)
                    do while(s>0)
                        if (.not.invariant(s,rdr%declaration,0)) exit
                        rdr%invariant_opening=s
                        s=enclosing(s)
                    end do
                end if
            end associate
        end do
        info%reads=reads(:nreads)
        if (present(include_writes)) then
            if (.not.include_writes) return
        end if
        allocate(used(nreads),source=0)
        allocate(info%writes(count(writer/=0)))
        j=0
        do a=1,m
            if (writer(a)==0) cycle
            j=j+1
            associate(w=>info%writes(j))
                w%action=a
                w%token=write_token(a)
                w%declaration=writer(a)
                if (g%actions(a)%kind==stmt_assignment.and..not.unsafe) then
                    t=writer(a)
                    if (local_scope(t)<0) local_scope(t)=independent_scope(t)
                    w%independent_local=local_scope(t)>0.and.local_scope(t)==idx%items(g%actions(a)%statement)%scope
                end if
                ! Negative visit IDs keep write searches separate from reads.
                call trace(a,writer(a),-j,w%definitions,entry,w%unknown,w%reads,w%reads_unknown)
                if (g%actions(a)%kind==stmt_do.and.w%reads_unknown) then
                    s=g%actions(a)%statement
                    do
                        i=enclosing(s)
                        if (i==0) exit
                        if (s/=i+1.or.idx%items(s)%closing/=idx%items(i)%closing-1) exit
                        if (.not.reset_counter(a,i)) exit
                        w%reset_opening=i
                        s=i
                    end do
                end if
            end associate
        end do
    contains
        logical function direct_object(obj)
            type(effect_subject), intent(in) :: obj
            direct_object=any(obj%locality==[0,locality_shared]).and.direct_root(obj)
        end function

        logical function direct_root(obj)
            type(effect_subject), intent(in) :: obj
            direct_root=.not.obj%indirect.and.obj%alias==0.and.obj%storage_group==0.and.obj%image==0.and. &
                iand(obj%root%attributes,is_target+is_pointer)==0
            if (direct_root) direct_root=idx%matches_declaration(obj%root,file_id)
        end function

        ! A LOCAL counted index has no write to the outer declaration
        ! at initialization or iteration end. Unsupported locality
        ! clauses retain a control barrier.
        logical function private_counter(obj,ev) result(ok)
            type(effect_subject), intent(in) :: obj
            type(effect_event), intent(in) :: ev
            ok=.false.
            if (obj%locality/=locality_local.or.unsafe.or.barrier(a)) return
            if (.not.direct_root(obj)) return
            if (independent_scope(obj%root%declaration_token)/=idx%items(s)%scope) return
            ok=(ev%operation==effect_undefine.and.ev%phase==phase_iteration_end).or. &
               (ev%operation==effect_define.and.obj%role==role_loop_variable.and.s==obj%construct+1)
        end function

        subroutine collect()
            integer :: j,kind,t,nroots,roots(r%count)
            kind=g%actions(a)%kind
            if (kind==stmt_continue.or.kind==stmt_entry) return
            nroots=0
            if (r%simple_call.and.r%gaps==gap_body) then
                if (limit_call()) return
            end if
            barrier(a)=r%storage_gaps(kind==stmt_if_stmt)/=0
            if (kind/=stmt_if_stmt.and.r%allocation_gap_only) barrier(a)=.false.
            if (barrier(a).and.r%pure_function_gap_only.and.r%gaps==gap_body) then
                call_gap(a)=.true.
                barrier(a)=.false.
            end if
            do j=1,r%count
                associate(ev=>r%events(j))
                    ! A guarded event belongs to the taken action, even
                    ! if it has no token (e.g. an implicit call effect).
                    if (kind==stmt_if_stmt.and.ev%guard==s) cycle
                    if (any(ev%operation==[effect_ieee,effect_shape,effect_presence,effect_allocation,effect_association, &
                        effect_type,effect_length])) cycle
                    if (ev%operation==effect_invoke.and.(ev%evidence==evidence_intrinsic.or.call_gap(a))) cycle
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
                        if (kind==stmt_do) then
                            if (private_counter(obj,ev)) cycle
                        end if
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
                        if (.not.direct_object(obj).or.ev%possible.or.ev%masked.or. &
                            (ev%evidence/=evidence_direct.and. &
                             .not.(ev%operation==effect_read.and.ev%evidence==evidence_intrinsic))) then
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
                            ! Keep possible scalar conflicts visible. A CFG
                            ! back edge cannot order concurrent iterations.
                            if (r%ncontrols>0) then
                                if (any(r%controls(:r%ncontrols)%kind==concurrent_iteration)) barrier(a)=.true.
                            end if
                            if ((kind==stmt_assignment.or.kind==stmt_do).and.writer(a)==0) then
                                writer(a)=t
                                write_token(a)=obj%token
                            else
                                barrier(a)=.true.
                            end if
                        else
                            if (nreads==size(reads)) then
                                allocate(more(2*nreads))
                                more(:nreads)=reads
                                call move_alloc(more,reads)
                            end if
                            nreads=nreads+1
                            reads(nreads)%action=a
                            reads(nreads)%token=obj%token
                            reads(nreads)%declaration=t
                        end if
                    end associate
                end associate
            end do
            if (kind/=stmt_if_stmt.and..not.barrier(a)) call limit_writes(roots(:nroots))
        end subroutine

        ! Prove separation from read-only pointer and TARGET inputs.
        ! Check every event, including definitions not tracked by the
        ! scalar search. No calls, component writes or association changes.
        logical function only_local_writes() result(ok)
            integer :: j,k,t,kind,gaps
            logical :: indirect_read
            ok=.false.
            if (unsafe.or.call_gap(a)) return
            kind=g%actions(a)%kind
            gaps=r%storage_gaps(kind==stmt_if_stmt)
            if (gaps/=0.and.gaps/=gap_alias) return
            if (kind==stmt_do.and.writer(a)==0) return
            indirect_read=.false.
            do j=1,r%count
                associate(ev=>r%events(j))
                    if (ev%operation==effect_ieee) cycle
                    if (ev%operation==effect_invoke.and.ev%evidence==evidence_intrinsic) cycle
                    if (ev%subject==0) return
                    associate(o=>r%subjects(ev%subject))
                        if (o%image/=0.or.o%alias/=0.or.o%storage_group/=0.or.o%callee/=0) return
                        if (ev%operation==effect_read) then
                            if (o%indirect.or.iand(o%root%attributes,is_pointer+is_target)/=0) then
                                if (o%rank/=0.or.o%first>o%last) return
                                if (.not.any(r%selections(o%first:o%last)%kind==select_index)) return
                                if (.not.any(ev%evidence==[evidence_direct,evidence_intrinsic])) return
                                indirect_read=indirect_read.or.o%indirect
                            end if
                            cycle
                        end if
                        if (ev%operation/=effect_define) return
                        if (ev%evidence/=evidence_direct.and. &
                            .not.(kind==stmt_do.and.ev%phase==phase_iteration.and.o%role==role_loop_variable)) return
                        if (.not.direct_object(o).or.o%rank/=0.or.ev%masked.or.ev%possible) return
                        t=o%root%declaration_token
                        if (t<=0) return
                        if (kind==stmt_do) then
                            if (writer(a)/=t) return
                            if (local_scope(t)<0) local_scope(t)=independent_scope(t)
                            k=local_scope(t)
                        else
                            if (kind/=stmt_assignment.or.o%first>o%last) return
                            if (any(r%selections(o%first:o%last)%kind/=select_index)) return
                            if (array_scope(t)<0) array_scope(t)=independent_scope(t,array=.true.)
                            k=array_scope(t)
                        end if
                        if (k==0.or.k/=idx%items(s)%scope) return
                    end associate
                end associate
            end do
            ok=gaps==0.or.indirect_read
        end function

        ! A pointer destination can alias other pointers, TARGET objects
        ! and actual arguments. Accept only independent local inputs.
        logical function independent_inputs(destination) result(ok)
            integer, intent(in) :: destination
            integer :: j,t,scope
            ok=.false.
            do j=1,r%count
                associate(ev=>r%events(j))
                    if (ev%operation==effect_ieee) cycle
                    if (ev%operation==effect_define) then
                        if (destination==0.or.ev%subject==destination) cycle
                        return
                    end if
                    if (ev%operation/=effect_read.or.ev%subject==0) return
                    associate(o=>r%subjects(ev%subject))
                        if (.not.direct_object(o).or.o%rank/=0) return
                        if (iand(o%root%attributes,is_constant)/=0) cycle
                        t=o%root%declaration_token
                        if (o%first<=o%last) then
                            if (any(r%selections(o%first:o%last)%kind/=select_index)) return
                            if (array_scope(t)<0) array_scope(t)=independent_scope(t,array=.true.)
                            scope=array_scope(t)
                        else
                            if (local_scope(t)<0) local_scope(t)=independent_scope(t)
                            scope=local_scope(t)
                        end if
                        if (scope==0.or.scope/=idx%items(s)%scope) return
                    end associate
                end associate
            end do
            ok=.true.
        end function

        ! A single assignment in a perfect counted nest. Each loop
        ! admitted here must vary a subscript of the same pointer array,
        ! never the object containing the pointer descriptor.
        subroutine check_store(store)
            type(pointer_store), intent(out) :: store
            integer :: j,id,first,child,p,h
            if (count(r%events(:r%count)%operation==effect_define)/=1) return
            j=findloc(r%events(:r%count)%operation,effect_define,dim=1)
            associate(ev=>r%events(j))
                if (ev%possible.or.ev%masked.or.ev%evidence/=evidence_direct) return
                id=ev%subject
            end associate
            if (id==0) return
            associate(o=>r%subjects(id))
                if (.not.o%indirect.or.o%rank/=0.or.o%alias/=0.or.o%storage_group/=0.or.o%image/=0) return
                if (.not.any(o%locality==[0,locality_shared])) return
                first=o%first
                do while(first<=o%last)
                    if (r%selections(first)%kind==select_index) exit
                    if (.not.any(r%selections(first)%kind==[select_indirect,select_component])) return
                    first=first+1
                end do
                if (first>o%last.or.first==o%first) return
                if (r%selections(first-1)%kind/=select_indirect) return
                associate(parts=>r%selections(first:o%last))
                    if (any(parts%kind/=select_index).or.any(parts%index_token==0)) return
                    if (.not.independent_inputs(id)) return
                    child=s
                    do
                        p=enclosing(child)
                        if (p==0.or.child/=p+1) exit
                        if (child==s) then
                            if (idx%items(p)%closing/=s+1) exit
                        else if (idx%items(child)%closing/=idx%items(p)%closing-1) then
                            exit
                        end if
                        h=header(p)
                        if (h==0) exit
                        if (.not.local_header(h).or..not.any(parts%index_token==write_token(h))) exit
                        store%opening=p
                        child=p
                    end do
                    if (store%opening==0) return
                    store%indices=parts%index_token
                    store%token=o%token
                end associate
            end associate
        end subroutine

        ! A pure subroutine can read host state, but cannot redefine it.
        ! Bound possible writes by the actuals of its writable dummies.
        ! Never turn INTENT(OUT) or INOUT into a definite assignment.
        logical function limit_call() result(limited_call)
            type(procedure_interface), pointer :: sig
            integer :: j,d,t,nroots,roots(r%count)
            logical, allocatable :: matched(:)
            limited_call=.false.
            if (r%count==0) return
            if (r%events(1)%operation/=effect_invoke.or.r%events(1)%subject==0) return
            associate(binding=>r%subjects(r%events(1)%subject)%root)
                if (binding%argument_status/=arguments_valid) return
                sig=>idx%signature(binding)
            end associate
            if (.not.associated(sig)) return
            if (.not.sig%pure_procedure.or..not.allocated(sig%dummy)) return
            allocate(matched(size(sig%dummy)),source=.false.)
            do d=1,size(sig%dummy)
                associate(arg=>sig%dummy(d))
                    if (arg%declared%rank/=0.or.any(arg%declared%category==[derived,unknown])) return
                    if (iand(arg%attributes,is_pointer+is_target+is_allocatable+is_optional+is_procedure)/=0) return
                    matched(d)=arg%value.or.arg%intent==intent_in
                    if (.not.matched(d).and..not.any(arg%intent==[intent_out,intent_inout])) return
                end associate
            end do
            nroots=0
            do j=2,r%count
                associate(ev=>r%events(j))
                    if (ev%evidence/=evidence_interface.or.ev%subject==0.or.ev%masked) return
                    if (.not.any(ev%operation==[effect_read,effect_define,effect_undefine])) return
                    associate(obj=>r%subjects(ev%subject))
                        if (.not.direct_object(obj).or.obj%rank/=0.or.obj%selected) return
                        if (iand(obj%root%attributes,is_allocatable)/=0) return
                        if (ev%operation==effect_read) cycle
                        d=obj%dummy
                        if (d<1.or.d>size(matched)) return
                        t=obj%root%declaration_token
                        matched(d)=.true.
                        if (any(roots(:nroots)==t)) cycle
                        nroots=nroots+1
                        roots(nroots)=t
                    end associate
                end associate
            end do
            if (.not.all(matched)) return
            call limit_writes(roots(:nroots))
            call_gap(a)=.true.
            limited_call=.true.
        end function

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

        ! Walk parents in the CFG's source numbering, even when the
        ! semantic context includes statements from other files.
        integer function enclosing(statement) result(p)
            integer, intent(in) :: statement
            integer :: child
            child=statement
            do
                p=idx%items(child)%parent
                if (p==0) return
                if (p>=child.or.idx%items(p)%closing<statement) then
                    p=0
                    return
                end if
                if (idx%items(p)%kind==stmt_do) return
                child=p
            end do
        end function

        ! A perfect nest reinitializes its inner counter before any use.
        ! Reject references in either header (including the inner bounds)
        ! and calls that could observe the counter through host association.
        logical function reset_counter(action,outer) result(ok)
            integer, intent(in) :: action,outer
            integer :: k
            ok=.false.
            if (header(outer)==0) return
            if (writer(header(outer))==0) return
            associate(v=>idx%context)
                do k=g%actions(header(outer))%first,g%actions(action)%last
                    if (k==write_token(action)) cycle
                    if (same_name(v%text,v%lo,v%hi,v%hash,k,write_token(action))) return
                end do
            end associate
            ok=invariant(outer,writer(action),action)
        end function

        ! Check all branches, including writes after the read. For an
        ! induction variable allow only the designated initialization.
        logical function invariant(opening,token,reset) result(ok)
            integer, intent(in) :: opening,token,reset
            integer :: closing,k
            ok=.false.
            if (unsafe) return
            if (local_scope(token)<0) local_scope(token)=independent_scope(token)
            if (local_scope(token)==0) return
            closing=idx%items(opening)%closing
            if (closing<=opening) return
            k=header(opening)
            if (k==0) return
            do while(k<=m)
                if (g%actions(k)%statement>closing) exit
                if (block(k)/=0) then
                    if (writer(k)==token.and.k/=reset) return
                    if (reset/=0.and.call_gap(k)) return
                    if (uncertain(k,token)) return
                end if
                k=k+1
            end do
            ok=.true.
        end function

        integer function independent_scope(token,array) result(scope)
            integer, intent(in) :: token
            logical, optional, intent(in) :: array
            type(attribute_info) :: attrs
            integer :: d,owner,k
            logical :: element
            element=.false.
            if (present(array)) element=array
            scope=0
            d=declaration(token)
            if (d==0) return
            owner=idx%items(d)%scope
            if (.not.any(idx%items(owner)%kind==[stmt_function,stmt_subroutine,stmt_program])) return
            do k=1,size(idx%items(d)%decl%entities)
                if (idx%items(d)%decl%entities(k)%tokens%first/=token) cycle
                attrs=idx%attributes(d,k)
                if (attrs%name/=token.or.attrs%dummy/=0.or.attrs%result_name/=0) return
                if (merge(attrs%association_incomplete,attrs%incomplete,element)) return
                if (attrs%common_object/=0.or.attrs%blank_common) return
                if (attrs%saved.and..not.attrs%scope_save) return
                if (any(attrs%first([attr_pointer,attr_target,attr_allocatable,attr_codimension, &
                    attr_bind])/=0)) return
                if (element.neqv.(attrs%first(attr_dimension)/=0)) return
                scope=owner
                return
            end do
        end function

        ! Start before the action. For a write, also collect intervening
        ! reads of the old value. Reads in the previous writer's RHS
        ! precede its definition and therefore belong to the older value.
        subroutine trace(action,token,id,definitions,entry,unknown,prior_reads,reads_unknown)
            integer, intent(in) :: action,token,id
            integer, allocatable, intent(out) :: definitions(:)
            logical, intent(out) :: entry,unknown
            integer, allocatable, optional, intent(out) :: prior_reads(:)
            logical, optional, intent(out) :: reads_unknown
            integer :: k,l
            logical :: missing_reads
            top=0
            entry=.false.
            unknown=unsafe.or.uncertain(action,token)
            missing_reads=.false.
            call predecessors(entry,id,action,.not.present(prior_reads))
            do while(top>0)
                k=stack(top)
                top=top-1
                if (writer(k)==token) then
                    found(k)=id
                    ! A definite intrinsic assignment replaces its old
                    ! destination even if evaluating the RHS has gaps.
                    cycle
                end if
                if (uncertain(k,token)) unknown=.true.
                if (present(prior_reads)) then
                    if (call_gap(k)) missing_reads=.true.
                    do l=first_read(k),last_read(k)
                        if (reads(l)%declaration==token) used(l)=id
                    end do
                end if
                call predecessors(entry,id,k,.false.)
            end do
            definitions=pack([(k,k=1,m)],found==id)
            if (present(prior_reads)) prior_reads=pack([(k,k=1,nreads)],used==id)
            if (present(reads_unknown)) reads_unknown=unknown.or.missing_reads
        end subroutine

        subroutine predecessors(entry,id,action,initial)
            logical, intent(inout) :: entry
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
                    entry=.true.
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
