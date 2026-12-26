! Physical indexing, expansion and source snapshot reuse.
program test_frontend
    use frontend, only: analysis_request, source_file, analyze_file, analyze_buffer
    use preprocessing, only: options, header_cache
    use expansion, only: occurrence_set
    use expression_regions, only: region_list, collect_regions
    use flint_roles, only: role_rhs
    use expressions, only: expression_tree, read_expression, multiply, literal_node, parse_complete
    use project, only: project_file, unit_model, project_unit, summarize, collect_project, file_bindings, &
        project_lookup
    use binding_maps, only: data_binding, binding_map, binding_result, projected, uncovered, unresolved, &
        conflicting, nonprojectable, unbound
    use bulk_scanner, only: inactive_bit, matches_key
    use syntax, only: statement, classify
    implicit none
    type(source_file) :: source
    type(options) :: config
    type(analysis_request) :: request
    character(*), parameter :: path='tests/fixtures/geometry.F90'
    logical :: ok
    integer :: t,active

    config%enabled=.true.
    request%semantic=.true.
    call analyze_file(path,config,request,source,ok)
    if (.not.ok) error stop 'Configured analysis failed'
    associate(idx=>source%index, view=>source%index%view)
        if (allocated(idx%units)) error stop 'Unexpected physical unit table'
        if (size(view%units)/=2) error stop 'Expected module and function'
        if (.not.any(idx%kinds(:idx%lexemes)>=inactive_bit)) error stop 'Missing inactive branch'
        if (view%count/=1) error stop 'Expected one invocation'
        t=view%expansions(1)%first
        if (.not.matches_key(view%text,view%lo(t),view%hi(t),'2')) error stop 'Wrong expansion'
        if (.not.matches_key(source%text,view%source_lo(t),view%source_hi(t),'scale')) error stop 'Lost invocation'
        call check_regions()
        active=idx%statements
    end associate

    ! Reusing the result for a raw scan must discard the earlier view.
    config%enabled=.false.
    request=analysis_request(physical_units=.true.)
    call analyze_file(path,config,request,source,ok)
    if (.not.ok) error stop 'Raw analysis failed'
    if (allocated(source%index%view%text).or.source%history%used/=0) error stop 'Stale semantic state'
    if (size(source%index%units)/=2) error stop 'Missing physical units'
    if (source%index%statements/=active+1) error stop 'Expected both branches'
    call check_paste()
    call check_headers()
    call check_refresh()
    call check_snapshot()
    call check_projection()
contains
    subroutine check_regions()
        type(statement), allocatable :: st(:)
        type(region_list) :: regions
        type(expression_tree) :: tree
        integer :: s,i
        associate(v=>source%index%view)
            call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,st)
            s=v%expansions(1)%statement
            call collect_regions(v,s,st(s),regions)
            if (regions%count/=1.or..not.regions%complete()) error stop 'Missing assignment region'
            associate(r=>regions%items(1))
                if (r%role /= role_rhs .or. r%tokens%first /= v%expansions(1)%first .or. r%tokens%last /= v%stmt(s+1)) &
                    error stop 'Wrong semantic region'
                call read_expression(v,r%tokens,tree)
                if (tree%count/=5.or.tree%status/=parse_complete) error stop 'Missing product tree'
                i=tree%root
                if (tree%nodes(i)%kind/=multiply.or.tree%nodes(i)%last/=r%tokens%last) error stop 'Outer product'
                i=tree%nodes(i)%child
                if (tree%nodes(i)%kind/=multiply.or.tree%nodes(i)%parent/=tree%root) error stop 'Left association'
                i=tree%nodes(i)%child
                if (tree%nodes(i)%kind/=literal_node.or.tree%nodes(i)%token/=r%tokens%first) error stop 'Macro literal'
            end associate
            call collect_regions(v,1,st(1),regions)
            if (regions%count/=0.or..not.regions%complete()) error stop 'Unexpected module expression'
        end associate
    end subroutine check_regions

    subroutine check_paste()
        logical :: ok
        character(*), parameter :: code='#define CAT(a,b) a ## b'//new_line(' ')//'integer :: CAT(my,Var)'
        type(source_file) :: file
        type(occurrence_set) :: hits
        integer :: k,left
        file%text=transfer(code,[' '])
        call analyze_buffer('memory',options(enabled=.true.,cpp_mode='paste'),analysis_request(semantic=.true.),file,ok)
        if (.not.ok) error stop 'Paste failed'
        associate(v=>file%index%view)
            k=v%expansions(1)%first
            if (.not.matches_key(v%text,v%lo(k),v%hi(k),'myvar')) error stop 'Wrong pasted name'
            left=index(code,'CAT(my')-1
            if (v%source_lo(k)/=left.or.v%source_hi(k)/=len(code)) error stop 'Lost paste site'
            call v%occurrences(1,left+4,left+6,hits)
            if (.not.hits%opaque.or..not.hits%expanded) error stop 'Unprotected paste argument'
            if (allocated(hits%tokens)) then
                if (size(hits%tokens)/=0) error stop 'Generated name attributed to one argument'
            end if
        end associate
    end subroutine check_paste

    subroutine check_headers()
        logical :: ok
        integer :: clock,src,h,i,stat
        character(48) :: base
        character(:), allocatable :: header,main
        type(options) :: opts
        call system_clock(clock)
        write(base,'(a,i0)') 'test-include-',clock
        header=trim(base)//'.h'
        main=trim(base)//'.F90'
        opts%enabled=.true.
        open(newunit=src,file=main,status='new')
        write(src,'(a)') '#include "'//header//'"','#if FLAG','integer i','#endif','end'
        close(src)
        do i=1,0,-1
            open(newunit=h,file=header,status='new')
            write(h,'(a,i0)') '#define FLAG ',i
            close(h)
            call analyze_file(main,opts,analysis_request(),source,ok)
            stat=source%index%statements
            open(newunit=h,file=header,status='old')
            close(h,status='delete')
            if (.not.ok.or.stat/=1+i) error stop 'Stale header contents'
        end do
        open(newunit=src,file=main,status='old')
        close(src,status='delete')
    end subroutine check_headers

    subroutine check_refresh()
        logical :: ok
        type(project_file), target :: files(1)
        type(unit_model), target :: external,import_group
        type(project_lookup) :: imports
        type(project_unit), allocatable :: units(:)
        type(binding_map) :: map
        type(source_file) :: file
        type(options) :: opts
        type(analysis_request) :: req
        character(*), parameter :: a='subroutine run; real f(2,2)        ; print *, f(1,2); end'
        character(*), parameter :: b='subroutine run; real, external::f,g; print *, f(1,2); end'
        opts%enabled=.true.
        req%semantic=.true.
        file%text=transfer(a,[' '])
        call analyze_buffer('memory',opts,req,file,ok)
        if (.not.ok) error stop 'Initial analysis failed'
        call summarize(file%index%view,files(1),ok)
        call imports%link(files,import_group,ok)
        if (.not.ok) error stop 'Cannot link imports'
        call imports%select_view(1,file%index%view,ok)
        if (.not.ok) error stop 'Rejected current import view'
        if (imports%allows_intrinsic(file%index%view,huge(0),'abs')) error stop 'Accepted unknown project scope'
        call collect_project(files,external,units,ok,bindings_only=.true.)
        if (.not.ok) error stop 'Cannot link snapshot'
        ! Same token count, spelling and offset at the use, different binding.
        file%text=transfer(b,[' '])
        call analyze_buffer('memory',opts,req,file,ok)
        if (.not.ok) error stop 'Changed source analysis failed'
        call imports%select_view(1,file%index%view,ok)
        if (ok) error stop 'Accepted stale import view'
        call file_bindings(units,1,file%index%view,map,ok)
        if (ok.or.allocated(map%slot)) error stop 'Projected stale binding'
        file%text=transfer(a,[' '])
        call opts%initial%define('FLAG','1')
        call analyze_buffer('memory',opts,req,file,ok)
        call file_bindings(units,1,file%index%view,map,ok)
        if (ok) error stop 'Accepted changed macro inputs'
        file%text=transfer('#if 1'//achar(10),[' '])
        call analyze_buffer('memory',opts,req,file,ok)
        if (ok.or.allocated(file%index%view%stmt).or.file%index%statements/=0) error stop 'Stale failed analysis'
        call opts%initial%undefine('FLAG')
        file%text=transfer(a,[' '])
        call analyze_buffer('memory',opts,req,file,ok)
        if (.not.ok) error stop 'Failed to recover'
        call file_bindings(units,1,file%index%view,map,ok)
        if (.not.ok.or..not.allocated(map%slot)) error stop 'Rejected identical reconstruction'
        if (count(map%slot/=0)/=1.or.map%answers(1)%kind/=data_binding) error stop 'Missing reconstructed binding'
        call file_bindings(units,2,file%index%view,map,ok)
        if (ok.or.allocated(map%slot)) error stop 'Invalid file accepted'
        file%text=transfer('! empty',[' '])
        call analyze_buffer('memory',opts,req,file,ok)
        call summarize(file%index%view,files(1),ok)
        call collect_project(files,external,units,ok,bindings_only=.true.)
        call file_bindings(units,1,file%index%view,map,ok)
        if (.not.ok.or.allocated(map%slot)) error stop 'Expected valid empty map'
        file%text=transfer(a,[' '])
        call analyze_buffer('memory',opts,req,file,ok)
        call file_bindings(units,1,file%index%view,map,ok)
        if (ok) error stop 'Accepted stale empty map'
    end subroutine check_refresh

    subroutine check_snapshot()
        logical :: ok
        type(header_cache), target :: cache
        type(options) :: opts
        type(source_file) :: file
        type(analysis_request) :: req
        type(project_file), target :: files(1)
        type(project_unit), allocatable :: units(:)
        type(unit_model), target :: external
        type(binding_map) :: map
        character(64) :: path,headers(35)
        integer :: i,u,clock
        call system_clock(clock)
        cache%pinned=.true.
        opts%enabled=.true.
        opts%cache=>cache
        req=analysis_request(semantic=.true.,capture_headers=.true.)
        write(path,'(a,i0,a)') 'snapshot-',clock,'.F90'
        open(newunit=u,file=path,status='new')
        do i=1,35
            write(headers(i),'(i0,a)') i,'.'//trim(path)
            write(u,'(a)') '#include "'//trim(headers(i))//'"'
        end do
        write(u,'(a)') '#if FLAG','integer i','#endif','end'
        close(u)
        do i=1,35
            open(newunit=u,file=headers(i),status='new')
            if (i==35) write(u,'(a)') '!'//repeat(' ',65536),'#define FLAG 1'
            close(u)
        end do
        call analyze_file(trim(path),opts,req,file,ok)
        if (.not.ok.or.file%index%statements/=2) error stop 'Initial snapshot failed'
        call summarize(file%index%view,files(1),ok,history=file%history)
        call collect_project(files,external,units,ok,bindings_only=.true.)
        if (.not.ok) error stop 'Header project failed'
        ! A changed declaration in an include need not change any tokens
        ! in the main view. An uncached reconstruction must still reject it.
        open(newunit=u,file=headers(1),status='replace')
        write(u,'(a)') 'real x'
        close(u)
        nullify(opts%cache)
        call analyze_buffer(trim(path),opts,req,file,ok)
        if (.not.ok) error stop 'Header refresh failed'
        call file_bindings(units,1,file%index%view,map,ok)
        if (ok) error stop 'Stale header binding accepted'
        call summarize(file%index%view,files(1),ok,history=file%history,types=.true.)
        if (ok.or.files(1)%complete) error stop 'Typed sites accepted separate header snapshots'
        opts%cache=>cache
        open(newunit=u,file=path,status='old')
        close(u,status='delete')
        do i=1,35
            open(newunit=u,file=headers(i),status='old')
            close(u,status='delete')
        end do
        req%capture_headers=.false.
        call analyze_buffer(trim(path),opts,req,file,ok)
        if (.not.ok.or.file%index%statements/=2) error stop 'Snapshot reread changed input'
        call file_bindings(units,1,file%index%view,map,ok)
        if (.not.ok) error stop 'Rejected pinned header snapshot'
    end subroutine check_snapshot

    subroutine check_projection()
        logical :: ok
        character(*), parameter :: nl=achar(10), code='#define DUP(x) x+x'//nl//'#define QUOTE(x) "x"'//nl// &
            'subroutine run; real, external :: f; print *, DUP(f(1,2)), mystery(3), QUOTE(f(3)); end'
        type(source_file) :: file
        type(options) :: opts
        type(project_file), target :: files(1)
        type(project_unit), allocatable :: units(:)
        type(unit_model), target :: external
        type(binding_map) :: map
        type(binding_result) :: answer
        type(occurrence_set) :: hits
        integer :: left,status
        logical :: covered
        opts%enabled=.true.
        file%text=transfer(code,[' '])
        call analyze_buffer('lookup',opts,analysis_request(semantic=.true.),file,ok)
        if (.not.ok) error stop 'Projection input failed'
        associate(v=>file%index%view)
            call summarize(v,files(1),ok)
            call collect_project(files,external,units,ok,bindings_only=.true.)
            call file_bindings(units,1,v,map,ok)
            if (.not.ok) error stop 'Cannot map projected sites'
            call map%at(1,answer,covered)
            if (covered.or.answer%kind/=unbound) error stop 'Unindexed keyword reported as covered'
            left=index(code,'mystery')-1
            call v%occurrences(3,left,left+7,hits)
            call map%project_binding(hits,answer,status)
            if (status/=unresolved) error stop 'Unknown function mistaken for absent site'
            left=index(code,'f(3)')-1
            call v%occurrences(3,left,left+1,hits)
            call map%project_binding(hits,answer,status)
            if (.not.hits%opaque.or.status/=nonprojectable) error stop 'Opaque projection accepted'
            left=index(code,'f(1,2)')-1
            call v%occurrences(3,left,left+1,hits)
            if (size(hits%tokens)/=2) error stop 'Lost repeated argument'
            call map%project_binding(hits,answer,status)
            if (status/=projected.or..not.answer%callable()) error stop 'Missing repeated binding'
            map%answers(map%slot(hits%tokens(2)))%kind=data_binding
            call map%project_binding(hits,answer,status)
            if (status/=conflicting.or.answer%kind/=unbound) error stop 'Conflicting projection accepted'
            map%slot(hits%tokens(1))=0
            call map%project_binding(hits,answer,status)
            if (status/=uncovered.or.answer%kind/=unbound) error stop 'Partial projection accepted'
        end associate
    end subroutine check_projection
end program test_frontend
