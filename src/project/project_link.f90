! Establish host relationships and resolve names across file summaries.
! Entry 1 groups externals. The remaining entries are contiguous by file.
! Typed readers retain the export cache for queries after linking.
module project_link
    use flint_statements, only: stmt_procedure
    use flint_statements, only: stmt_block, stmt_external, stmt_interface, stmt_module, stmt_submodule, stmt_type
    use iso_fortran_env, only: error_unit
    use bulk_scanner, only: lower, bucket
    use binding_maps, only: binding_result, procedure_binding, ambiguous_binding, unbound, opaque_binding
    use project_resolution, only: lookup_cache, resolve, child
    use project_model, only: project_file, project_unit, unit_model, call_ref, visible
    use project_model, only: site_call, site_designator, site_type, site_dispatch
    implicit none
    private
    public :: collect_project, published
contains
    subroutine collect_project(files,external,entries,ok,bindings_only,saved_cache)
        class(project_file), target, intent(in) :: files(:)
        type(unit_model), target, intent(out) :: external
        type(project_unit), allocatable, intent(out) :: entries(:)
        type(lookup_cache), optional, allocatable, intent(out) :: saved_cache
        logical, intent(out) :: ok
        logical, optional, intent(in) :: bindings_only
        logical :: edges, duplicate, typing
        integer :: f,i,j,k,n,base
        integer, allocatable :: counts(:)
        type(lookup_cache), allocatable :: cache
        allocate(cache)
        typing = present(saved_cache)
        edges = .true.
        if (present(bindings_only)) edges = .not. bindings_only
        ok = .false.
        external%name = 'External'
        external%kind = stmt_external
        external%snapshots = files%snapshot
        n = 1
        do f=1,size(files)
            if (.not. files(f)%complete) then
                if (edges) return
                cycle
            end if
            n = n + ubound(files(f)%units, 1)
        end do
        allocate(entries(n))
        call cache%initialize(n, typing)
        entries(1)%unit => external
        entries(1)%key = 'External'
        n = 1
        do f=1,size(files)
            if (.not. files(f)%complete) cycle
            base = n
            do i=1,ubound(files(f)%units, 1)
                n = n + 1
                entries(n)%unit => files(f)%units(i)
                associate(e => entries(n),d => files(f)%units(i))
                    e%file = f
                    e%local = i
                    e%key = lower(d%name)
                    if (d%kind == stmt_block) then
                        e%parent = base + d%parent
                        ! Make BLOCK-local types searchable for typed
                        ! queries. Documentation excludes BLOCK subtrees.
                        if (typing) e%root = entries(e%parent)%root
                        cycle
                    end if
                    if (d%kind == stmt_module .or. d%kind == stmt_submodule) then
                        call cache%register_module(e%key, n, duplicate)
                        if (duplicate .and. edges) then
                            write(error_unit,'(a)') 'Duplicate module: '//d%name
                            return
                        end if
                        e%root = n
                        cycle
                    end if
                    if (d%abstract .and. d%kind /= stmt_type) then
                        ! An abstract body can import host names without
                        ! becoming a callable child of the host.
                        if (d%body .and. d%parent > 0) e%parent = base + d%parent
                        cycle
                    end if
                    if (d%kind == stmt_interface .and. (len(d%name) == 0 .or. d%specifics%n == 0)) cycle
                    e%parent = base + d%parent
                    if (d%parent == 0) then
                        e%parent = 1
                        entries(1)%root = 1
                    end if
                    e%root = entries(e%parent)%root
                end associate
            end do
        end do
        ! A submodule can precede its host in traversal order.
        do i=2,n
            if (.not. allocated(entries(i)%unit%host)) cycle
            j = cache%provider(entries(i)%unit%host)
            if (j == 0) cycle
            k = j
            do while(k > 1)
                if (k == i) then
                    if (edges) then
                        write(error_unit,'(a)') 'Cyclic submodule ancestry: '//entries(i)%key
                        return
                    end if
                    j = 0
                    exit
                end if
                k = entries(k)%parent
            end do
            entries(i)%parent = j
            if (j>1) entries(j)%has_submodules=.true.
        end do
        ! Small scopes use one chain. Large scopes keep source order
        ! within each bucket, including generic/specific overloads.
        allocate(counts(n), source=0)
        do i=2,n
            j = entries(i)%parent
            if (j == 0 .or. entries(i)%root == 0 .or. entries(i)%root == i) cycle
            counts(j) = counts(j) + 1
        end do
        do j=1,n
            if (counts(j) < 16) cycle
            allocate(entries(j)%children)
            allocate(entries(j)%children%slot(2*counts(j)+1), source=0)
        end do
        do i=n,2,-1
            j = entries(i)%parent
            if (j == 0 .or. entries(i)%root == 0 .or. entries(i)%root == i) cycle
            if (allocated(entries(j)%children)) then
                associate(head => entries(j)%children%slot)
                    k = bucket(entries(i)%key, size(head))
                    entries(i)%next_sibling = head(k)
                    head(k) = i
                end associate
            else
                entries(i)%next_sibling = entries(j)%first_child
                entries(j)%first_child = i
            end if
        end do
        ! 15.6.2.5 paragraph 3. Search only the containing module and
        ! its ancestors, after all child tables and host links exist.
        do i=2,n
            if (entries(i)%unit%kind/=stmt_procedure) cycle
            j=entries(i)%parent
            do while(j>1)
                if (entries(j)%unit%kind/=stmt_module.and.entries(j)%unit%kind/=stmt_submodule) exit
                k=child(entries,j,entries(i)%key,.true.,module_interface=.true.)
                if (k>0) entries(i)%interface_owner=k
                if (k/=0) exit
                j=entries(j)%parent
            end do
        end do
        call cache%index_imports(entries)
        call link_calls(entries, edges, cache, typing)
        if (present(saved_cache)) call move_alloc(cache, saved_cache)
        ok = .true.
    end subroutine

    subroutine link_calls(entries,emit_edges,cache,typing)
        type(project_unit), intent(inout) :: entries(:)
        logical, intent(in) :: emit_edges, typing
        type(lookup_cache), intent(inout) :: cache
        type(binding_result) :: answer
        integer :: i,j,n,k,scope,h
        integer, allocatable :: queries(:),previous(:),heads(:),next(:)
        type(call_ref) :: edge
        character(:), allocatable :: key
        type(call_ref), allocatable :: edges(:)
        do i=1,size(entries)
            associate(d => entries(i)%unit)
                if (typing.and.d%count==0.and..not.emit_edges.and.d%specifics%n==0) cycle
                ! Navigation retains imports and type references inside BLOCK.
                if ((entries(i)%root == 0 .and. d%kind /= stmt_block) .or. &
                    (d%count == 0 .and. (entries(i)%root == i .or. d%kind == stmt_block))) then
                    allocate(entries(i)%calls(0), entries(i)%specifics(0))
                    cycle
                end if
                allocate(entries(i)%specifics(d%specifics%n))
                do j=1,d%specifics%n
                    entries(i)%specifics(j) = child(entries, entries(i)%parent, d%specifics%list(j)%value, .true.)
                end do
                allocate(edges(merge(d%count, 0, emit_edges)), entries(i)%bindings(d%count))
                allocate(queries(2*d%count+1), source=0)
                allocate(previous(d%count))
                if (emit_edges) allocate(heads(2*d%count+1), next(d%count), source=0)
                n = 0
                sites: do j=1,d%count
                    associate(site => d%sites(j))
                        if (site%form == site_dispatch) cycle
                        key = lower(d%spellings(site%first:site%last))
                        scope = i - entries(i)%local + site%scope
                        ! Component names do not hide type names in the
                        ! enclosing scope (e.g. type(box) :: box).
                        if (site%form == site_type .and. d%kind == stmt_type) scope = entries(i)%parent
                        ! Query identity includes BLOCK scope and call form.
                        ! Chain the first occurrences within this caller only.
                        h = modulo(ieor(bucket(key, size(queries)), scope), size(queries)) + 1
                        k = queries(h)
                        do while(k /= 0)
                            associate(prior => d%sites(k))
                                if (prior%scope == site%scope .and. prior%form == site%form) then
                                    if (lower(d%spellings(prior%first:prior%last)) == key) then
                                        entries(i)%bindings(j) = entries(i)%bindings(k)
                                        cycle sites
                                    end if
                                end if
                            end associate
                            k = previous(k)
                        end do
                        previous(j) = queries(h)
                        queries(h) = j
                        answer = resolve(entries, cache, scope, key, site%form, edge%origin, edge%remote)
                        entries(i)%bindings(j) = answer
                        if (.not. emit_edges .or. (site%form /= site_call .and. site%form /= site_designator)) cycle
                        edge%target = 0
                        edge%ambiguous = answer%kind == ambiguous_binding
                        select case(answer%kind)
                        case (procedure_binding)
                            edge%target = answer%owner
                        case (ambiguous_binding,unbound,opaque_binding)
                            ! Retain diagnostic and unindexed-module references.
                        case default
                            cycle
                        end select
                        ! Collapse repeated references only after lexical lookup.
                        h = modulo(ieor(bucket(key, size(heads)), edge%target), size(heads)) + 1
                        k = heads(h)
                        do while(k /= 0)
                            if (edges(k)%target == edge%target .and. lower(edges(k)%label) == key) then
                                if (edge%target /= 0) cycle sites
                                if (edges(k)%ambiguous .eqv. edge%ambiguous) then
                                    if (edges(k)%origin == edge%origin .and. edges(k)%remote == edge%remote) cycle sites
                                end if
                            end if
                            k = next(k)
                        end do
                        n = n + 1
                        next(n) = heads(h)
                        heads(h) = n
                        edge%label = d%spellings(site%first:site%last)
                        edges(n) = edge
                    end associate
                end do sites
                if (emit_edges) deallocate(heads, next)
                call ordered_calls(edges(:n), entries(i)%calls)
                deallocate(edges, queries, previous)
            end associate
        end do
    end subroutine

    ! Stable merge of integer indices avoids repeatedly copying strings.
    subroutine ordered_calls(edges,calls)
        type(call_ref), intent(inout) :: edges(:)
        type(call_ref), allocatable, intent(out) :: calls(:)
        integer, allocatable :: order(:),work(:)
        integer :: n,i,j,k,a,b,c,width
        n = size(edges)
        allocate(calls(n))
        if (n == 0) return
        allocate(order(n), work(n))
        order = [(i,i=1,n)]
        width = 1
        do while(width < n)
            do a=1,n,2*width
                b = min(n+1, a+width)
                c = min(n+1, b+width)
                i = a
                j = b
                do k=a,c-1
                    if (i < b .and. j < c) then
                        if (edges(order(i))%label <= edges(order(j))%label) then
                            work(k) = order(i)
                            i = i + 1
                            cycle
                        end if
                    end if
                    if (j < c) then
                        work(k) = order(j)
                        j = j + 1
                    else
                        work(k) = order(i)
                        i = i + 1
                    end if
                end do
            end do
            order = work
            width = 2 * width
        end do
        do i=1,n
            associate(e => edges(order(i)),out => calls(i))
                out%target = e%target
                out%ambiguous = e%ambiguous
                call move_alloc(e%label, out%label)
                call move_alloc(e%origin, out%origin)
                call move_alloc(e%remote, out%remote)
            end associate
        end do
    end subroutine

    logical function published(entries,idx)
        type(project_unit), intent(in) :: entries(:)
        integer, intent(in) :: idx
        integer :: parent
        parent = entries(idx)%parent
        published = .false.
        if (parent == 0) return
        published = parent == entries(idx)%root .and. visible(entries(parent)%unit, entries(idx)%key)
    end function

end module project_link
