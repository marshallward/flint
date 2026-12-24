! Exercise view lifetimes using only public native interfaces.
program test_lifecycle
    use flint_analysis, only: analysis_file, analysis_set, analysis_request, document, read_document
    use flint_source, only: source_file, index_file, metrics
    use flint_semantics, only: semantic_index
    implicit none
    character(*), parameter :: code = 'program p; print *, 1; end'
    character(*), parameter :: path = 'tests/fixtures/demo.f90'
    type(source_file) :: source
    type(analysis_file), target :: file
    type(semantic_index), target :: idx
    type(analysis_set), target :: project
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
end program test_lifecycle
