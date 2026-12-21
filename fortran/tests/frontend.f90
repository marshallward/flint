! Exercise the analysis archive without the CLI, renderer or formatter.
program test_frontend
    use frontend, only: analysis_request, source_file, analyze_file, index_buffer, source_index
    use preprocessing, only: options
    use bulk_scanner, only: inactive_bit, matches_key
    use syntax, only: statement, classify
    use symbols, only: entity_ref, local_names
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
contains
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
