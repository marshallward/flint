module analysis_visitors
    use flint_project, only: project_visitor
    use flint_macros, only: macro_visitor
    implicit none
    type, extends(project_visitor) :: references
        integer :: count=0
        character(32) :: name,role,parent
        integer :: line
    contains
        procedure :: accept => reference
    end type
    type, extends(macro_visitor) :: directives
        integer :: count=0
    contains
        procedure :: accept => directive
    end type
contains
    subroutine reference(self,name,role,parent,path,line,level,last)
        class(references), intent(inout) :: self
        character(*), intent(in) :: name,role,parent,path
        integer, intent(in) :: line,level
        logical, intent(in) :: last
        if (index(path,'tests/fixtures/')/=1.or.level>1) error stop 'Unexpected project location'
        self%count=self%count+1
        self%name=name
        self%role=role
        self%parent=parent
        self%line=line
    end subroutine

    subroutine directive(self,name,path,line,op,body)
        class(directives), intent(inout) :: self
        character(*), intent(in) :: name,path,op,body
        integer, intent(in) :: line
        self%count=self%count+1
        if (name=='DEBUG'.and.(op/='ifdef'.or.line/=7)) error stop 'Conditional location'
    end subroutine
end module

program test_analysis
    use analysis_visitors, only: references, directives
    use flint_source, only: source_file, metrics, index_file
    use flint_analysis, only: analysis_file, options, document, doc_issue, policy
    use flint_semantics, only: semantic_index, region_list, statement_access, dependency_cursor
    use flint_project, only: project_index, string
    use flint_macros, only: macro_index
    use source_edits, only: edit_batch, apply_edits
    use formatting, only: assignment
    implicit none
    type(source_file) :: source
    type(analysis_file), target :: file
    type(semantic_index), target :: idx
    type(project_index), target :: project
    type(options) :: config
    type(metrics) :: stats,bulk
    type(document) :: doc
    type(doc_issue), allocatable :: issues(:)
    type(region_list) :: regions
    type(statement_access) :: uses
    type(dependency_cursor) :: cursor
    type(macro_index) :: macros
    type(directives) :: cpp
    type(references) :: hits
    type(string) :: paths(2)
    type(policy) :: style
    type(edit_batch) :: edits
    character, allocatable :: snapshot(:),output(:)
    integer :: i,status
    logical :: ok,blocked

    paths(1)%value='tests/fixtures/geometry.F90'
    paths(2)%value='tests/fixtures/demo.f90'
    config%enabled=.true.
    call source%load(paths(1)%value,ok,config)
    if (.not.ok) error stop 'Source load'
    call source%statistics(stats,extended=.true.)
    call index_file(paths(1)%value,bulk,ok,config,.true.)
    if (.not.ok.or.stats%arguments/=2.or.stats%functions/=1.or.stats%directives/=3) error stop 'Statistics'
    if (bulk%arguments/=stats%arguments.or.bulk%statements/=stats%statements) error stop 'Bulk index'
    call file%load(paths(1)%value,ok,config)
    if (.not.ok) error stop 'Analysis load'
    call file%documentation(doc,ok)
    if (.not.ok) error stop 'Documentation'
    call doc%missing(paths(1)%value,.true.,.true.,issues,i)
    if (i/=4.or.issues(1)%line/=1) error stop 'Missing documentation'
    call idx%build(file)
    if (idx%count()/=8.or.idx%items(6)%kind/='assignment') error stop 'Semantic statements'
    do i=1,6
        call idx%regions(i,regions,access=.true.)
        call idx%dependencies(i,regions,uses,cursor)
    end do
    if (uses%count/=3.or.uses%destination==0.or.uses%unresolved/=0) error stop 'Assignment dependencies'
    if (idx%spelling(uses%items(uses%destination)%token)/='area') error stop 'Destination spelling'
    call macros%build(paths,ok,cpp)
    if (.not.ok.or.cpp%count/=2.or.macros%keys%n/=2) error stop 'Macro inventory'
    if (macros%totals(2)%before_set/=1) error stop 'Before-set test'
    call project%build(paths,config,ok)
    if (.not.ok) error stop 'Project build'
    call project%visit('calls','DEMO',1,hits,status)
    if (status/=0.or.hits%count/=2.or.hits%name/='geometry::area'.or.hits%line/=5) error stop 'Calls'
    hits%count=0
    call project%visit('uses','area',1,hits,status)
    if (status/=0.or.hits%count/=2.or.hits%role/='call'.or.hits%parent/='geometry::area') error stop 'Uses'
    call project%visit('callers','missing',1,hits,status)
    if (status/=1.or.hits%count/=2) error stop 'Missing definition'

    style%enabled=.false.
    style%enabled(assignment)=.true.
    call spacing('x=1')
    if (blocked.or.edits%count/=2) error stop 'Spacing edits'
    call apply_edits(file%source%text,edits%items(:edits%count),output,ok)
    if (.not.ok.or.size(output)/=5) error stop 'Apply spacing'
    if (transfer(output,'     ')/='x = 1'.or.size(file%source%text)/=3) error stop 'Changed snapshot'
    call spacing('x='//repeat('1',130))
    if (.not.blocked.or.edits%count/=0) error stop 'Line length guard'
    call file%load('tests/fixed/loops.f',ok,config)
    if (.not.ok) error stop 'Fixed load'
    call file%spacing_edits(style,edits,ok,blocked)
    if (ok.or.edits%count/=0) error stop 'Fixed form guard'
    if (doc%units(1)%name/='geometry'.or.doc%notes(2)%line/=5) error stop 'Independent documentation'
contains
    subroutine spacing(text)
        character(*), intent(in) :: text
        snapshot=transfer(text,[' '])
        call file%load('memory.f90',ok,config,snapshot=snapshot)
        if (.not.ok.or.allocated(snapshot)) error stop 'Snapshot ownership'
        call file%spacing_edits(style,edits,ok,blocked)
        if (.not.ok) error stop 'Spacing analysis'
    end subroutine
end program
