! Compact SIMD review. Keep the detailed and JSON reports in source order.
module vector_output
    use procedure_sources, only: procedure_file, procedure_body
    use semantic_views, only: semantic_source
    use control_flow, only: flow_graph
    use data_dependencies, only: data_graph
    use loop_dependencies, only: loop_summary
    use vectorization, only: vector_advice, element_update, reduction_candidate
    use report_options, only: cfg_options
    use cfg_output, only: tokens, num
    implicit none
    private
    public :: vector_selection, vector_overview, reduction_label
    integer, parameter :: dependencies=1, access=2, candidates=3, warnings=4, unresolved=5, other=6
    character(28), parameter :: titles(*)=[character(28) :: 'Dependencies and conflicts','Memory access', &
        'SIMD candidates','Candidates with warnings','Unresolved','Other loops']
contains
    function reduction_label(v,r) result(text)
        type(semantic_source), intent(in) :: v
        type(reduction_candidate), intent(in) :: r
        character(:), allocatable :: text
        text=tokens(v,r%token,r%token)//': candidate '//trim(r%operation)//' reduction ('//trim(r%value_type)
        if (r%element) text=text//', array element'
        text=trim(text//'). '//r%caution())
    end function

    elemental integer function group(priority) result(id)
        character(*), intent(in) :: priority
        select case(priority)
        case('conflict','dependency')
            id=dependencies
        case('review-access')
            id=access
        case('check-compiler')
            id=candidates
        case('review-warnings')
            id=warnings
        case('unresolved')
            id=unresolved
        case default
            id=other
        end select
    end function

    subroutine vector_selection(advice,request,selected)
        type(vector_advice), intent(in) :: advice(:)
        type(cfg_options), intent(in) :: request
        integer, allocatable, intent(inout) :: selected(:)
        integer, allocatable :: ids(:)
        ids=group(advice%priority)
        if (request%candidates) selected=pack(selected,ids==candidates.or.ids==warnings)
        if (request%obstacles) selected=pack(selected,ids==dependencies.or.ids==access.or.ids==unresolved)
    end subroutine

    subroutine vector_overview(file,body,g,deps,loops,advice,selected,request)
        type(procedure_file), target, intent(in) :: file
        type(procedure_body), intent(in) :: body
        type(flow_graph), intent(in) :: g
        type(data_graph), intent(in) :: deps
        type(loop_summary), intent(in) :: loops(:)
        type(vector_advice), intent(in) :: advice(:)
        integer, intent(in) :: selected(:)
        type(cfg_options), intent(in) :: request
        type(semantic_source), pointer :: v
        integer :: counts(size(titles)),id,row,i,shown,limit,reductions,reduction_loops
        logical :: filtered
        character(:), allocatable :: last_path

        v=>file%view()
        filtered=request%candidates.or.request%obstacles
        limit=merge(size(selected),5,filtered)
        do id=1,size(titles)
            counts(id)=count(group(advice%priority)==id)
        end do
        reductions=0
        reduction_loops=0
        do row=1,size(selected)
            i=selected(row)
            if (size(advice(i)%reductions)==0) cycle
            reductions=reductions+size(advice(i)%reductions)
            reduction_loops=reduction_loops+1
        end do
        print '(a)', body%name//'  |  '//num(size(loops))//' loops  |  '//body%path
        print '(a)', 'SIMD advice only: safety and speedup are not proven.'
        if (filtered) then
            print '(a)', 'Selected: '//num(size(selected))//' '//trim(merge('candidates','obstacles ',request%candidates))
        else
            print '(a)', ''
            do id=1,size(titles)
                print '(i6,2x,a)', counts(id),trim(titles(id))
            end do
        end if
        if (reductions>0) print '(a)', '', 'Reduction candidates: '//num(reductions)// &
            '  |  Loops with candidates: '//num(reduction_loops)
        last_path=body%path
        do id=1,size(titles)
            if (id==unresolved.and..not.filtered.and.counts(id)>limit) then
                call summarize_unknowns()
                cycle
            end if
            shown=0
            do row=1,size(selected)
                i=selected(row)
                if (group(advice(i)%priority)/=id) cycle
                if (shown==0) then
                    print '(a)', '',trim(titles(id))//' ('//num(counts(id))//')'
                    if (id==access) print '(a)', &
                        '  Check for strided accesses. The first dimension varies fastest in contiguous arrays.'
                end if
                call entry(i,id)
                shown=shown+1
                if (shown==limit) exit
            end do
            if (shown>0.and.shown<counts(id)) print '(a)', '       ... '//num(counts(id)-shown)//' more'
        end do
        if (size(selected)==0) return
        if (request%strict_ieee.and.any(advice(selected)%ieee)) print '(a)', '', &
            'IEEE: check exception and rounding requirements before changing evaluation order.'
        if (any(advice(selected)%incoming)) print '(a)', 'Incoming scalar: verify its value before the loop.'
        if (any(advice(selected)%read_only_alias)) print '(a)', &
            'Read-only alias: check pointer association and input strides.'
        if (any(advice(selected)%pointer_destination)) print '(a)', &
            'Pointer destination: verify association and actual storage strides.'
        if (.not.filtered.and.any(counts>limit)) print '(a)', '', &
            'Overview limited to five examples per group. Use --candidates or --obstacles for full lists.'
        print '(a)', 'Use --detailed for all evidence. Confirm SIMD with compiler remarks and timings.'
    contains
        subroutine summarize_unknowns()
            ! Use matching lengths: GNU Fortran 11 and 12 can miss a
            ! shorter FINDLOC search value in a blank-padded array.
            character(48) :: cause
            character(len(cause)), allocatable :: causes(:)
            integer, allocatable :: totals(:)
            integer :: n,k,j,best
            allocate(causes(counts(unresolved)),totals(counts(unresolved)))
            totals=0
            n=0
            do k=1,size(loops)
                if (group(advice(k)%priority)/=unresolved) cycle
                cause=uncertainty(v,loops(k),.false.)
                j=findloc(causes(:n),cause,dim=1)
                if (j==0) then
                    n=n+1
                    j=n
                    causes(j)=cause
                end if
                totals(j)=totals(j)+1
            end do
            print '(a)', '', 'Unresolved ('//num(counts(unresolved))//', one representative issue per loop)'
            do k=1,n
                best=maxloc(totals(:n),dim=1)
                print '(i6,2x,a)', totals(best),trim(causes(best))
                totals(best)=0
            end do
        end subroutine

        subroutine entry(n,section)
            integer, intent(in) :: n,section
            integer :: line,h,j
            character(:), allocatable :: path,note,index_name
            h=loops(n)%header
            call file%locations%locate(v%source_lo(g%actions(h)%first),path,line)
            if (path/=last_path) print '(a)', '  '//path
            last_path=path
            note=''
            associate(item=>advice(n))
                select case(section)
                case(candidates,warnings)
                    do j=1,size(item%axes)
                        associate(a=>item%axes(j))
                            if (.not.a%indexed_write.or.a%pattern/='first-unit-step'.or.a%trips==1) cycle
                            if (note=='') then
                                note='SIMD axis to check: '
                            else
                                note=note//', '
                            end if
                            note=note//tokens(v,a%index_token,a%index_token)
                        end associate
                    end do
                case(access)
                    do j=1,size(item%axes)
                        associate(a=>item%axes(j))
                            if (.not.a%indexed_write) cycle
                            index_name=tokens(v,a%index_token,a%index_token)
                            if (note/='') note=note//'; '
                            if (a%later_example/=0) then
                                note=note//index_name//' varies dimension '//num(a%later_dimension)//' of '// &
                                    tokens(v,a%later_example,a%later_example)
                            else
                                note=note//index_name//' step '//num(a%step)
                            end if
                        end associate
                    end do
                case(unresolved)
                    note=uncertainty(v,loops(n),.true.)
                case(dependencies)
                    if (item%priority=='conflict') note='conflicting concurrent accesses'
                    if (any(deps%edges(loops(n)%carried)%unknown)) note=note//' (uncertain)'
                case(other)
                    select case(item%priority)
                    case('outer-loop')
                        note='check the inner loop first'
                    case('no-repetition')
                        note='at most one iteration'
                    case default
                        note='no tracked index-dependent write'
                    end select
                end select
                if (request%strict_ieee.and.item%ieee) note=note//'  [IEEE]'
                if (item%incoming) note=note//'  [incoming scalar]'
                if (item%read_only_alias) note=note//'  [read-only alias]'
                if (item%pointer_destination) note=note//'  [pointer destination]'
            end associate
            print '(i6,2x,a)', line,trim(source(h)//'  '//adjustl(note))
            if (section==dependencies) call explain_edges(n)
        end subroutine

        subroutine explain_edges(n)
            integer, intent(in) :: n
            integer :: j,example,k
            character(:), allocatable :: name,updates,reason
            updates=''
            example=0
            do j=1,size(loops(n)%warnings)
                associate(w=>loops(n)%warnings(j))
                    if (w%reason/='private-temporary') cycle
                    print '(a)', '        '//tokens(v,w%token,w%token)//': consider a private copy per iteration.'
                end associate
            end do
            do j=1,size(loops(n)%carried)
                associate(e=>deps%edges(loops(n)%carried(j)))
                    name=tokens(v,e%token,e%token)
                    if (e%kind=='RAW') then
                        k=findloc(advice(n)%reductions%token,e%token,dim=1)
                        if (k>0) then
                            print '(a)', '        '//reduction_label(v,advice(n)%reductions(k))
                            print '(a)', '          '//source(e%target)
                            cycle
                        end if
                    end if
                    if (e%source==e%target.and..not.allocated(e%axes).and.e%kind=='RAW') then
                        associate(previous=>deps%edges(loops(n)%carried(:j-1)))
                            if (any(previous%kind=='RAW'.and.previous%source==e%source.and. &
                                previous%target==e%target.and.previous%declaration==e%declaration)) cycle
                        end associate
                        if (updates/='') updates=updates//', '
                        updates=updates//name
                        if (example==0) example=e%source
                        cycle
                    end if
                    if (e%kind=='WAW'.and.e%source==e%target) then
                        associate(edges=>deps%edges(loops(n)%carried))
                            if (any(edges%kind=='RAW'.and.edges%source==e%source.and.edges%target==e%target.and. &
                                edges%declaration==e%declaration.and. &
                                (.not.allocated(e%axes).or.element_update(edges)))) cycle
                        end associate
                    end if
                    select case(e%kind)
                    case('RAW')
                        reason='may read a value written by an earlier iteration'
                        if (element_update(e)) reason='has a recurrence on the same array element'
                    case('WAR')
                        reason='may overwrite a value read by an earlier iteration'
                    case default
                        reason='may be written by multiple iterations'
                    end select
                    print '(a)', '        '//name//' '//reason
                    print '(a)', '          '//source(e%target)
                end associate
            end do
            if (example/=0) then
                print '(a)', '        Scalar recurrences: '//updates
                print '(a)', '          '//source(example)
            end if
        end subroutine

        function source(action) result(text)
            integer, intent(in) :: action
            character(:), allocatable :: text
            integer :: left,right,last
            associate(a=>g%actions(action))
                ! Joined views keep only start offsets. Look up the end
                ! in the original view, or use tokens for an included line.
                left=v%source_lo(a%first)
                last=a%last
                if (allocated(file%joined%stmt)) last=file%mapping%original_token(last)
                right=0
                if (last>0) right=file%source%index%view%source_hi(last)
                if (left>=0.and.right>left.and.right<=size(file%source%text)) then
                    text=transfer(file%source%text(left+1:right),repeat(' ',right-left))
                    if (index(text,achar(10))==0.and.index(text,achar(13))==0) return
                end if
                text=tokens(v,a%first,a%last)
            end associate
        end function
    end subroutine

    function uncertainty(v,loop,detail) result(note)
        type(semantic_source), intent(in) :: v
        type(loop_summary), intent(in) :: loop
        logical, intent(in) :: detail
        character(:), allocatable :: note
        integer :: j
        j=1
        do while(j<size(loop%issues))
            if (loop%issues(j)%token>0) exit
            j=j+1
        end do
        if (loop%issues(j)%token==0) j=1
        associate(issue=>loop%issues(j))
            select case(issue%reason)
            case('scalar-unknown')
                note='uncertain scalar value'
            case('alias-unknown')
                note='possible shared storage'
            case('control-transfer')
                note='control transfer'
            case('unsupported-loop','unknown-step')
                note='check bounds and step'
            case('array-unknown')
                select case(issue%cause)
                case('array-pointer')
                    note='pointer storage'
                case('array-target')
                    note='possible alias through TARGET'
                case('array-storage')
                    note='uncertain array storage'
                case('array-call-argument')
                    note='array passed to a procedure'
                case default
                    note='uncertain array access'
                end select
                if (detail) note=note//': '//tokens(v,issue%token,issue%token)
            case default
                note='incomplete statement effects'
            end select
        end associate
        if (detail.and.size(loop%issues)>1) note=note//' (+'//num(size(loop%issues)-1)//' more)'
    end function
end module vector_output
