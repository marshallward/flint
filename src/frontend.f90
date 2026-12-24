! Per-file analysis. The caller selects the views it needs, independently
! of how the results will be displayed or edited.
module frontend
    use iso_c_binding, only: c_bool
    use iso_fortran_env, only: int8, error_unit
    use bulk_scanner, only: scan_file, index_lexemes, outline, fixed_form
    use fixed_source, only: scan_fixed
    use source_selection, only: select_source, restore_gaps
    use continuations, only: joined_tokens, reconstruct
    use preprocessing, only: options, read_source, preprocess, validate_extensions, macro_history, macro_table, macro_timeline
    use expansion, only: semantic_source, expand_source, expansion_workspace
    use syntax, only: unit, collect_units
    implicit none
    private
    public :: source_file, source_index, analysis_request, analyze_file, analyze_buffer, index_buffer
    public :: token_view, logical_tokens, analysis_tokens

    type analysis_request
        logical :: physical_units=.false., semantic=.false., capture_headers=.false.
    end type

    ! Only the populated prefixes are meaningful. stmt has one terminal
    ! offset in addition to the starting offset of each physical statement.
    type source_index
        logical :: fixed=.false.
        integer :: tokens=0, statements=0, lexemes=0, unit_headers=0
        integer, allocatable :: lo(:), hi(:), hash(:), stmt(:), candidate(:), ends(:)
        integer(int8), allocatable :: kinds(:)
        type(joined_tokens) :: joined
        type(unit), allocatable :: units(:)
        type(semantic_source) :: view
    end type

    type source_file
        character, allocatable :: text(:)
        type(macro_history) :: history
        type(source_index) :: index
    end type

    ! Borrowed until the source is released. The common case aliases the
    ! physical index. Use source_lo/source_hi for physical locations.
    type token_view
        character, contiguous, pointer :: text(:)
        integer, contiguous, pointer :: lo(:),hi(:),source_lo(:),source_hi(:),hash(:),stmt(:),candidate(:)
        type(unit), contiguous, pointer :: units(:)=>null()
    end type
contains
    subroutine logical_tokens(text,idx,tokens)
        character, contiguous, target, intent(in) :: text(:)
        type(source_index), target, intent(in) :: idx
        type(token_view), intent(out) :: tokens
        integer :: n
        tokens%candidate=>idx%candidate(:idx%statements)
        if (allocated(idx%units)) tokens%units=>idx%units
        tokens%stmt=>idx%stmt(:idx%statements+1)
        n=tokens%stmt(idx%statements+1)
        tokens%lo=>idx%lo(:n)
        tokens%hi=>idx%hi(:n)
        tokens%hash=>idx%hash(:n)
        if (allocated(idx%joined%text)) then
            tokens%text=>idx%joined%text
            tokens%source_hi=>idx%joined%source_hi(:n)
        else
            tokens%text=>text
            tokens%source_hi=>tokens%hi
        end if
        tokens%source_lo=>tokens%lo
        if (allocated(idx%joined%source_lo)) tokens%source_lo=>idx%joined%source_lo(:n)
    end subroutine

    ! Statement numbers survive expansion, token numbers do not. Borrow
    ! the matching unit and declaration tables with the token stream.
    subroutine analysis_tokens(idx,logical_view,tokens)
        type(source_index), target, intent(in) :: idx
        type(token_view), intent(in) :: logical_view
        type(token_view), intent(out) :: tokens
        associate(v=>idx%view)
            if (.not.allocated(v%stmt)) then
                tokens=logical_view
                return
            end if
            tokens%text=>v%text
            tokens%lo=>v%lo
            tokens%hi=>v%hi
            tokens%source_lo=>v%source_lo
            tokens%source_hi=>v%source_hi
            tokens%hash=>v%hash
            tokens%stmt=>v%stmt
            tokens%candidate=>v%candidate
            tokens%units=>v%units
        end associate
    end subroutine

    subroutine analyze_file(path,config,request,source,ok)
        character(*), intent(in) :: path
        type(options), intent(in) :: config
        type(analysis_request), intent(in) :: request
        type(source_file), intent(out) :: source
        logical, intent(out) :: ok
        ok=.false.
        !$omp critical(file_io)
        call read_source(path,source%text)
        !$omp end critical(file_io)
        if (.not.allocated(source%text)) return
        call analyze_buffer(path,config,request,source,ok)
    end subroutine

    ! Rebuild views from the captured bytes. For a multi-pass project,
    ! use the same pinned header cache for the lifetime of those bytes.
    subroutine analyze_buffer(path,config,request,source,ok)
        character(*), intent(in) :: path
        type(options), intent(in) :: config
        type(analysis_request), intent(in) :: request
        type(source_file), intent(inout) :: source
        logical, intent(out) :: ok
        character, allocatable :: mask(:),selected(:)
        logical :: semantic
        ! A failed refresh must not expose old tables over new bytes.
        call clear_analysis(source%index,source%history)
        semantic=request%semantic.or.request%capture_headers
        if (config%enabled) then
            allocate(mask(size(source%text)))
            if (semantic) then
                call preprocess(config,path,source%text,ok,mask,source%history,request%capture_headers,selected)
            else
                call preprocess(config,path,source%text,ok,mask,selected=selected)
            end if
            if (.not.ok) then
                call clear_analysis(source%index,source%history)
                return
            end if
        else if (config%openmp) then
            call select_source(path,source%text,.false.,.true.,fixed_form(path,config%form),selected,ok)
            if (.not.ok) return
        end if
        source%history%fixed=fixed_form(path,config%form)
        source%history%fixed_length=config%fixed_length
        if (config%openmp) call source%history%inputs%add_string('openmp')
        if (semantic) then
            call index_buffer(path,source%text,source%index,ok,config%standard,request%physical_units,mask,source%history, &
                              fixed=source%history%fixed,fixed_length=config%fixed_length,selected=selected)
        else
            call index_buffer(path,source%text,source%index,ok,config%standard,request%physical_units,mask, &
                              fixed=source%history%fixed,fixed_length=config%fixed_length,selected=selected)
        end if
        if (.not.ok) call clear_analysis(source%index,source%history)
    end subroutine

    ! INTENT(OUT) releases nested arrays and restores component defaults
    ! without constructing temporary copies of the index and macro history.
    subroutine clear_analysis(idx,history)
        type(source_index), intent(out) :: idx
        type(macro_history), intent(out) :: history
    end subroutine

    ! A captured include already has its own bytes, active mask and macro
    ! environment. Index those directly, without rereading or preprocessing.
    ! Supplying a macro table (even an empty one) requests a semantic view.
    subroutine index_buffer(path,text,idx,ok,standard,physical_units,mask,macros,timeline,workspace,fixed,fixed_length,selected)
        character, contiguous, optional, target, intent(in) :: selected(:)
        character, contiguous, pointer :: input(:)
        logical, optional, intent(in) :: fixed
        integer, optional, intent(in) :: fixed_length
        character(*), intent(in) :: path
        character, contiguous, target, intent(in) :: text(:)
        type(source_index), target, intent(out) :: idx
        logical, intent(out) :: ok
        logical, intent(in) :: standard,physical_units
        character, optional, intent(in) :: mask(:)
        class(macro_table), optional, intent(in) :: macros
        type(macro_timeline), optional, intent(in) :: timeline
        type(expansion_workspace), optional, intent(inout) :: workspace
        integer, allocatable :: events(:)
        integer :: m,k,counts(4),i,width
        logical :: continued
        logical(c_bool), allocatable :: unmarked(:)
        type(token_view) :: tokens

        ok=.false.
        m=size(text)
        input=>text
        if (present(selected)) input=>selected
        allocate(idx%ends(2*m+1),idx%kinds(2*m+1))
        idx%fixed=fixed_form(path)
        if (present(fixed)) idx%fixed=fixed
        if (idx%fixed) then
            width=72
            if (present(fixed_length)) width=fixed_length
            if (width/=0.and.(width<7.or.width>4096)) then
                write(error_unit,'(a)') path//': invalid fixed line length'
                return
            end if
            allocate(idx%lo(m),idx%hi(m),idx%stmt(m+1),idx%hash(m))
            call scan_fixed(path,input,mask,standard,width,idx%ends,idx%kinds,idx%lo,idx%hi,idx%hash,idx%stmt,idx%joined,counts,ok)
            if (.not.ok) return
            k=counts(4)
            if (standard.and..not.present(mask)) then
                call validate_extensions(path,text,idx%ends(:k),idx%kinds(:k),.true.,ok,directives_only=.true.)
                if (.not.ok) return
            end if
            allocate(events(counts(2)),idx%candidate(counts(2)))
            continued=.false.
        else
            k=scan_file(input,idx%ends,.true.,mask,idx%kinds)
            if (k<0) then
                write(error_unit,'(a,i0)') path//': scanner error at byte ', -k
                return
            end if
            if (standard) then
                call validate_extensions(path,input,idx%ends(:k),idx%kinds(:k),.not.present(mask),ok,physical=text)
                if (.not.ok) return
            end if
            allocate(idx%lo(k),idx%hi(k),idx%stmt(k+1),idx%hash(k),events(k),idx%candidate(k))
            call index_lexemes(input,idx%lo,idx%hi,idx%stmt,idx%hash,events,idx%candidate, &
                               idx%ends(:k),idx%kinds(:k),counts,continued,unmarked)
        end if
        idx%tokens=counts(1)
        idx%statements=counts(2)
        if (present(selected)) call restore_gaps(text,selected,idx%ends,idx%kinds,k)
        idx%lexemes=k
        if (continued) then
            call reconstruct(text,idx%lo,idx%hi,idx%hash,idx%stmt(:idx%statements+1),idx%joined,ok,unmarked)
            if (.not.ok) then
                write(error_unit,'(a)') path//': cannot reconstruct continued statement'
                return
            end if
        end if
        call logical_tokens(text,idx,tokens)
        if (allocated(idx%joined%text)) then
            call outline(tokens%text,tokens%lo,tokens%hi,tokens%stmt,events,idx%candidate,counts(3))
        end if
        idx%unit_headers=count(events(:counts(3))>0)
        if (physical_units) call collect_units(tokens%text,tokens%lo,tokens%hi,tokens%stmt,events(:counts(3)),idx%units)
        ok=.true.
        if (present(macros)) then
            call expand_source(path,tokens%text,tokens%lo,tokens%hi,tokens%hash,tokens%stmt, &
                               macros,idx%view,ok,idx%joined%source_hi,idx%ends(:k),idx%kinds(:k),timeline,workspace, &
                               idx%joined%source_lo)
            if (.not.ok) return
            associate(id=>idx%view%snapshot)
                id=macros%inputs
                if (present(timeline)) then
                    call id%add_integer(timeline%used)
                    do i=1,timeline%used
                        call id%add_integer(timeline%points(i)%offset)
                        call id%add_integer(timeline%points(i)%version)
                    end do
                end if
                call id%add_string(path)
                if (idx%fixed) then
                    call id%add_string('fixed')
                    call id%add_integer(width)
                end if
                call id%add_integer(merge(1,0,standard))
                call id%add_bytes(text)
                if (present(mask)) call id%add_bytes(mask)
            end associate
        end if
    end subroutine
end module
