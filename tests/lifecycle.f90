! Exercise view lifetimes using only public native interfaces.
program test_lifecycle
    use flint_analysis, only: analysis_file, analysis_set, analysis_request, document, read_document
    use flint_source, only: source_file, index_file, metrics
    use flint_semantics, only: semantic_index, reference_binding, region_list, expression_tree, data_binding
    use flint_semantics, only: name_resolution, name_dependency, name_unavailable, name_unknown, &
                               name_local, name_project, name_intrinsic
    use flint_semantics, only: procedure_interface, intent_in, intent_out
    implicit none
    character(*), parameter :: code = 'program p; print *, 1; end'
    character(*), parameter :: path = 'tests/fixtures/demo.f90'
    type(source_file) :: source
    type(analysis_file), target :: file
    type(semantic_index), target :: idx
    type(analysis_set), target :: project
    type(reference_binding) :: binding
    type(procedure_interface), pointer :: sig
    integer, allocatable :: slots(:)
    type(name_resolution) :: info
    type(reference_binding), allocatable :: bindings(:)
    type(region_list) :: regions
    type(expression_tree) :: tree
    integer, allocatable :: kinds(:)
    character(:), allocatable :: dependency
    integer :: provider
    type(document) :: doc
    type(metrics) :: stats
    character, allocatable :: bytes(:)
    logical :: ok

    if (idx%statement_count() /= 0 .or. idx%token_count() /= 0) error stop 'Empty index'
    call index_file(path, stats, ok)
    if (.not. ok) error stop 'Default statistics'
    call read_document(path, doc, ok)
    if (.not. ok) error stop 'Default documentation'
    call file%load(path, ok)
    if (.not. ok) error stop 'Default analysis'
    call idx%build(file)
    if (idx%statement_count() /= stats%statements) error stop 'Statement count'

    call source%load_string('memory.f90', code, ok)
    if (.not. ok) error stop 'Source string'
    call file%load_string('memory.f90', code, ok)
    if (.not. ok) error stop 'Analysis string'
    call file%release_tokens()
    call idx%build(file)
    if (idx%statement_count() /= source%statement_count() .or. idx%count() /= 3) error stop 'Statement bounds'
    if (idx%token_count() /= source%token_count()) error stop 'Token bounds'
    if (idx%spelling(idx%token_count()) /= 'end') error stop 'Last token'

    call project%select_file(1, file, ok)
    if (ok) error stop 'Selected before link'
    call project%reserve(1)
    call project%capture(0, file, ok, types=.true., operands=.false.)
    if (ok) error stop 'Invalid slot'
    call project%capture(1, file, ok, types=.true., operands=.false.)
    if (.not. ok) error stop 'Capture after releasing scanner tables'
    call project%link(.true., ok)
    if (.not. ok) error stop 'Link'
    call project%capture(1, file, ok, types=.true., operands=.false.)
    if (ok) error stop 'Replaced borrowed summary'
    call project%link(.true., ok)
    if (ok) error stop 'Replaced active reader'
    call project%select_file(1, file, ok)
    if (.not. ok) error stop 'Lost original link'

    call file%take_snapshot(bytes)
    if (transfer(bytes, code) /= code) error stop 'Snapshot spelling'
    call file%load('memory.f90', ok, snapshot=bytes)
    if (.not. ok .or. allocated(bytes)) error stop 'Snapshot transfer'
    call project%select_file(1, file, ok)
    if (.not. ok) error stop 'Matching reload'
    call file%load_string('memory.f90', code, ok, request=analysis_request(semantic=.false.))
    if (.not. ok) error stop 'Physical view'
    call project%select_file(1, file, ok)
    if (ok) error stop 'Selected physical view'
    call file%load('memory.f90', ok, snapshot=bytes)
    if (ok) error stop 'Reused moved snapshot'

    ! The summary owns the provider label after the source has been released.
    call project%reserve(2)
    call file%load_string('api.f90','module api; use absent, only: exported=>remote; real :: values(2);'// &
                          'interface send; module procedure send_i,send_r; end interface; '// &
                          'contains; subroutine run; end; '// &
                          'subroutine send_i(x,y); integer,intent(in)::x,y; end; '// &
                          'subroutine send_r(y,x); real,intent(out)::x,y; end; end module',ok)
    if (.not.ok) error stop 'Load provider'
    dependency='lib/api.f90'
    call project%capture(2,file,ok,types=.true.,operands=.false.,dependency_path=dependency)
    if (.not.ok) error stop 'Capture provider'
    dependency='overwritten'
    call file%load_string('app.f90','program app; use api, only: go=>run, a=>values, x=>exported, put=>send;'// &
                          'call go; print *,a(1); call put(y=2,x=1); call put(y=a(2),x=a(1)); '// &
                          'call put(y=.true.,x=.false.); call x(1); end',ok)
    if (.not.ok) error stop 'Load client'
    call project%capture(1,file,ok,types=.true.,operands=.false.)
    if (.not.ok) error stop 'Capture client'
    call project%link(.true.,ok)
    if (.not.ok) error stop 'Link dependency'
    call project%select_file(1,file,ok)
    if (.not.ok) error stop 'Select client'
    call idx%build(file,types=.false.,lookup=project%imports)
    info=idx%resolve_name(4,'GO')
    if (info%status/=name_dependency.or.info%file/=2) error stop 'Specific before inference'
    if (info%dependency_path/='lib/api.f90') error stop 'Specific source'
    info=idx%resolve_name(4,'X')
    if (info%status/=name_unavailable.or.info%file/=0) error stop 'Unavailable re-export'
    if (info%module_name/='absent'.or.info%remote_name/='remote') error stop 'Re-export rename'
    info=idx%resolve_name(4,'remote')
    if (info%status/=name_unknown.or.allocated(info%module_name)) error stop 'Rename leaked'
    call idx%regions(4,regions)
    call idx%parse(4,regions%items(1),tree)
    call idx%bind(4,tree,bindings)
    call idx%bind(4,tree,kinds)
    if (kinds(tree%root)/=data_binding) error stop 'Imported array needs no inference'
    if (bindings(tree%root)%kind/=data_binding) error stop 'Linked compact and record bindings disagree'
    call idx%build(file,lookup=project%imports)
    binding=idx%call_binding(3)
    call idx%provider(binding,provider,dependency)
    if (provider/=2.or..not.allocated(dependency)) error stop 'Missing provider'
    if (dependency/='lib/api.f90') error stop 'Provider label'
    call idx%provider(reference_binding(),provider,dependency)
    if (provider/=0.or.allocated(dependency)) error stop 'Stale provider'
    binding=idx%call_binding(5,slots)
    sig=>idx%signature(binding)
    if (.not.associated(sig).or..not.allocated(slots)) error stop 'Integer generic selection'
    if (any(slots/=[2,1]).or.sig%dummy(slots(1))%intent/=intent_in) error stop 'Integer generic mapping'
    binding=idx%call_binding(6,slots)
    sig=>idx%signature(binding)
    if (.not.associated(sig).or..not.allocated(slots)) error stop 'Real generic selection'
    if (any(slots/=[1,2]).or.sig%dummy(slots(1))%intent/=intent_out) error stop 'Real generic mapping'
    binding=idx%call_binding(7,slots)
    if (allocated(slots)) error stop 'Rejected generic has no association'
    binding=idx%call_binding(8,slots)
    if (allocated(slots)) error stop 'Unavailable import has no association'

    call file%load_string('standalone.f90','module m; integer :: n; end module; program p; use m;'// &
                          'use iso_fortran_env, only: int32; integer :: x; print *, x,n; end',ok)
    if (.not.ok) error stop 'Standalone source'
    call idx%build(file,types=.false.)
    info=idx%resolve_name(8,'n')
    if (info%status/=name_project.or.info%file/=1) error stop 'Same file USE'
    info=idx%resolve_name(8,'X')
    if (info%status/=name_local.or.info%incomplete) error stop 'Local object'
    info=idx%resolve_name(8,'int32')
    if (info%status/=name_intrinsic) error stop 'Intrinsic module'
    info=idx%resolve_name(0,'n')
    if (info%status/=name_unknown.or..not.info%incomplete) error stop 'Invalid scope'
    call file%load_string('new.f90','program p; use absent, only: n; end',ok)
    if (.not.ok) error stop 'Replacement source'
    call idx%build(file)
    info=idx%resolve_name(3,'n')
    if (info%status/=name_unavailable) error stop 'Stale standalone lookup'
end program test_lifecycle
