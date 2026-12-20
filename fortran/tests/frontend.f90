! Exercise the analysis archive without the CLI, renderer or formatter.
program test_frontend
    use frontend, only: analysis_request, source_file, analyze_file
    use preprocessing, only: options
    use bulk_scanner, only: inactive_bit, matches_key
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
end program
