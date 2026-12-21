! Exercise the analysis archive without the CLI, renderer or formatter.
program test_frontend
    use frontend, only: analysis_request, source_file, analyze_file, analyze_buffer, index_buffer, source_index
    use preprocessing, only: options, macro_table, header_cache
    use project, only: project_file, unit_model, project_unit, summarize, collect_project, names, sort_names
    use bulk_scanner, only: inactive_bit, matches_key
    use syntax, only: statement, classify
    use symbols, only: entity_ref, local_names, data_binding, procedure_binding, intrinsic_binding, indirect_binding, &
                       ambiguous_binding, type_binding, real_type
    implicit none
    type(source_file) :: source
    type(options) :: config
    type(analysis_request) :: request
    character(*), parameter :: path='fixtures/geometry.F90'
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
    call check_references()
    call check_project()
    call check_headers()
    call check_scopes()
    call check_bindings()
    call check_membership()
    call check_snapshot()
    call check_edges()
contains
    subroutine check_snapshot()
        type(header_cache), target :: cache
        type(options) :: opts
        type(source_file) :: file
        type(analysis_request) :: req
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
        open(newunit=u,file=path,status='old')
        close(u,status='delete')
        do i=1,35
            open(newunit=u,file=headers(i),status='old')
            close(u,status='delete')
        end do
        req%capture_headers=.false.
        call analyze_buffer(trim(path),opts,req,file,ok)
        if (.not.ok.or.file%index%statements/=2) error stop 'Snapshot reread changed input'
    end subroutine

    subroutine check_edges()
        type(project_file), target :: files(2)
        type(unit_model), target :: external
        type(project_unit), allocatable :: units(:)
        character(:), allocatable :: code,defs
        character(4) :: key
        integer :: i
        code='subroutine run;'
        defs=''
        do i=64,1,-1
            write(key,'(a,i3.3)') 'p',i
            code=code//'call '//key//';call P'//key(2:)//';block;call '//key//';end block;'
            defs=defs//'subroutine '//key//';end;'
        end do
        call summarize_buffer(code//'end',files(1))
        call summarize_buffer(defs,files(2))
        call collect_project(files,external,units,ok)
        if (.not.ok.or.size(units(2)%calls)/=64) error stop 'Duplicated edges'
        if (size(units(2)%bindings)/=192) error stop 'Lost repeated or block occurrences'
        do i=1,64
            write(key,'(a,i3.3)') 'p',i
            associate(d=>units(2)%unit,site=>units(2)%unit%sites(3*(64-i)+2))
                if (d%spellings(site%first:site%last)/='P'//key(2:)) error stop 'Lost occurrence spelling'
            end associate
            if (units(2)%calls(i)%label/=key) error stop 'Incorrect edge order'
            if (units(units(2)%calls(i)%target)%key/=key) error stop 'Incorrect sibling lookup'
        end do
    end subroutine
    subroutine check_membership()
        type(names) :: words
        character(32) :: key
        integer :: i,slot
        do i=4096,1,-1
            write(key,'(a,i4.4)') 'field_',i
            call words%add(trim(key),slot)
            if (slot/=4097-i) error stop 'Lost insertion order'
        end do
        call sort_names(words)
        do i=1,4096
            write(key,'(a,i4.4)') 'field_',i
            call words%add(key,slot)
            if (slot/=i) error stop 'Stale sorted membership index'
        end do
        if (words%n/=4096.or.words%has('field_4097')) error stop 'Incorrect membership'
    end subroutine

    subroutine check_bindings()
        type(project_file), target :: files(2)
        type(unit_model), target :: external
        type(project_unit), allocatable :: units(:)
        call summarize_buffer('subroutine run(cb); use api, only: table, pair; procedure(real) cb; '// &
            'real score; print *,table(1),table(2),max(1,2),cb(1),score(1),pair(1); '// &
            'block; use api; use other; call work; end block; end',files(1))
        call summarize_buffer('module api; real table(2); type pair; integer n; end type; '// &
            'contains; subroutine work; end; end module; module other; contains; subroutine work; end; '// &
            'end module; real function score(i); integer i; score=i; end',files(2))
        call collect_project(files,external,units,ok)
        if (.not.ok) error stop 'Binding project failed'
        associate(b=>units(2)%bindings)
            if (size(b)/=7) error stop 'Lost occurrences'
            if (any(b%kind/=[data_binding,data_binding,intrinsic_binding,indirect_binding, &
                procedure_binding,type_binding,ambiguous_binding])) error stop 'Incorrect occurrence binding'
            if (b(1)%owner/=b(2)%owner.or.b(1)%entity/=b(2)%entity) error stop 'Repeated reference changed identity'
            if (b(1)%numeric/=real_type.or.units(b(1)%owner)%key/='api') error stop 'Lost imported declaration'
            if (units(b(5)%owner)%key/='score') error stop 'Lost typed function'
        end associate
        if (size(units(2)%calls)/=2) error stop 'Non-call entered presentation edges'
    end subroutine

    subroutine check_headers()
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
    end subroutine

    subroutine check_scopes()
        type(project_file), target :: files(2)
        type(unit_model), target :: external
        type(project_unit), allocatable :: units(:)
        integer :: i
        call summarize_buffer('module api; contains; subroutine work; end; end module; '// &
            'subroutine work; end; integer function max(a,b); integer a,b; max=-1; end',files(1))
        call summarize_buffer('use api, other=>work; call work; call other; print *, max(1,2); end; '// &
            'subroutine run; call work; block; use api, only: work; call work; end block; end; '// &
            'subroutine explicit; integer, external :: max; print *, max(1,2); end',files(2))
        call collect_project(files,external,units,ok)
        if (.not.ok) error stop 'Scope linking failed'
        if (units(6)%unit%kind/='program') error stop 'Lost unnamed program'
        do i=6,7
            if (size(units(i)%calls)/=2) error stop 'Lost scoped call or linked intrinsic'
            if (.not.any(units(i)%calls%target==3)) error stop 'Missing module work'
            if (.not.any(units(i)%calls%target==4)) error stop 'Missing external work'
        end do
        if (size(units(9)%calls)/=1) error stop 'Lost explicit external'
        if (units(9)%calls(1)%target/=5) error stop 'Wrong explicit external'
        deallocate(units)
        call summarize_buffer('subroutine run; call max; end; subroutine max; end',files(1))
        call collect_project(files(:1),external,units,ok)
        if (.not.ok) error stop 'Subroutine linking failed'
        if (size(units(2)%calls)/=1) error stop 'Mistook subroutine for intrinsic function'
        if (units(2)%calls(1)%target/=3) error stop 'Wrong MAX subroutine'
    end subroutine

    subroutine summarize_buffer(code,file)
        character(*), intent(in) :: code
        type(project_file), intent(out) :: file
        type(source_index) :: idx
        type(macro_table) :: macros
        character :: text(len(code))
        text=transfer(code,text)
        call index_buffer('memory',text,idx,ok,standard=.true.,physical_units=.false.,macros=macros)
        if (.not.ok) error stop 'Project source analysis failed'
        call summarize(idx%view,file,ok)
        if (.not.ok) error stop 'Project summary failed'
    end subroutine

    subroutine check_project()
        type(project_file), target :: files(2)
        type(unit_model), target :: external
        type(project_unit), allocatable :: units(:)
        integer :: i,target
        call summarize_buffer('subroutine run; use iso_fortran_env; use api; real, external :: value; '// &
            'call work; call sum(); print *, value(1), max(1,2); end',files(1))
        call summarize_buffer('module api; contains; subroutine work; end; subroutine sum; end; end module; '// &
            'real function value(i); integer i; value=i; end',files(2))
        ! Neither the input buffers nor their token tables survive here.
        call collect_project(files,external,units,ok)
        if (.not.ok) error stop 'Project linking failed'
        if (size(units(2)%calls)/=3) error stop 'Expected three calls and no edge to intrinsic max'
        do i=1,3
            target=units(2)%calls(i)%target
            if (target==0) error stop 'Unresolved procedure'
            if (units(target)%file/=2.or.units(target)%key/=units(2)%calls(i)%label) error stop 'Wrong call target'
        end do
    end subroutine

    subroutine check_references()
        character(*), parameter :: code='subroutine run; real :: x, Y(2,2); block; real, external :: y; '// &
            'print *, y(1,2); end block; print *, y(1,2); end'
        character :: text(len(code))
        type(source_index) :: idx
        type(statement), allocatable :: st(:)
        type(local_names) :: full,stream
        type(entity_ref) :: ref
        integer :: scope,s,scratch(len(code))

        text=transfer(code,text)
        call index_buffer('memory',text,idx,ok,standard=.true.,physical_units=.true.)
        if (.not.ok) error stop 'In-memory analysis failed'
        associate(lo=>idx%lo,hi=>idx%hi,hash=>idx%hash,stmt=>idx%stmt(:idx%statements+1))
            call classify(text,lo,hi,hash,stmt,idx%units,st)
            call full%build(st,hash)
            call stream%init(idx%statements)
            scope=0
            do s=1,idx%statements
                if (st(s)%opens) call stream%enter(scope,s)
                if (st(s)%kind=='declaration') call stream%declare(text,lo,hi,hash,stmt(s)+1,stmt(s+1),scope,s,scratch)
                if (s==5.or.s==7) then
                    t=stmt(s)+4
                    ref=full%find(text,lo,hi,hash,t,scope,host=.true.)
                    call check_ref(ref,s)
                    ref=stream%find(text,lo,hi,hash,t,scope,host=.true.)
                    call check_ref(ref,s)
                    if (s==5) then
                        ref=full%find(text,lo,hi,hash,st(2)%decl%entities(1)%tokens%first,scope,host=.false.)
                        if (ref%statement/=0) error stop 'Local-only lookup found a host declaration'
                    end if
                end if
                if (st(scope)%closing==s) call stream%leave(scope)
            end do
        end associate
    end subroutine

    subroutine check_ref(ref,s)
        type(entity_ref), intent(in) :: ref
        integer, intent(in) :: s
        if (s==5) then
            if (ref%scope/=3.or.ref%statement/=4.or.ref%entity/=1.or..not.ref%callable) error stop 'Wrong block procedure'
        else
            if (ref%scope/=1.or.ref%statement/=2.or.ref%entity/=2.or.ref%callable) error stop 'Wrong host array'
        end if
    end subroutine
end program
