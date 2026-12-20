! Per-file analysis. The caller selects the views it needs, independently
! of how the results will be displayed or edited.
module frontend
    use iso_fortran_env, only: int8, error_unit
    use bulk_scanner, only: scan_file, index_lexemes
    use preprocessing, only: options, read_source, preprocess, validate_extensions, macro_history, macro_table
    use expansion, only: semantic_source, expand_source
    use syntax, only: unit, collect_units
    implicit none
    private
    public :: source_file, source_index, analysis_request, analyze_file, index_buffer

    type analysis_request
        logical :: physical_units=.false., semantic=.false., capture_headers=.false.
    end type

    ! Only the populated prefixes are meaningful. stmt has one terminal
    ! offset in addition to the starting offset of each physical statement.
    type source_index
        integer :: tokens=0, statements=0, lexemes=0, unit_headers=0
        integer, allocatable :: lo(:), hi(:), hash(:), stmt(:), candidate(:), ends(:)
        integer(int8), allocatable :: kinds(:)
        type(unit), allocatable :: units(:)
        type(semantic_source) :: view
    end type

    type source_file
        character, allocatable :: text(:)
        type(macro_history) :: history
        type(source_index) :: index
    end type
contains
    subroutine analyze_file(path,config,request,source,ok)
        character(*), intent(in) :: path
        type(options), intent(in) :: config
        type(analysis_request), intent(in) :: request
        type(source_file), intent(out) :: source
        logical, intent(out) :: ok
        character, allocatable :: mask(:)
        logical :: semantic

        ok=.false.
        !$omp critical(file_io)
        call read_source(path,source%text)
        !$omp end critical(file_io)
        if (.not.allocated(source%text)) return
        semantic=request%semantic.or.request%capture_headers
        if (config%enabled) then
            allocate(mask(size(source%text)))
            if (semantic) then
                call preprocess(config,path,source%text,ok,mask,source%history,request%capture_headers)
            else
                call preprocess(config,path,source%text,ok,mask)
            end if
            if (.not.ok) return
        end if
        if (semantic) then
            call index_buffer(path,source%text,source%index,ok,config%standard,request%physical_units,mask,source%history)
        else
            call index_buffer(path,source%text,source%index,ok,config%standard,request%physical_units,mask)
        end if
    end subroutine

    ! A captured include already has its own bytes, active mask and macro
    ! environment. Index those directly, without rereading or preprocessing.
    ! Supplying a macro table (even an empty one) requests a semantic view.
    subroutine index_buffer(path,text,idx,ok,standard,physical_units,mask,macros)
        character(*), intent(in) :: path
        character, contiguous, intent(in) :: text(:)
        type(source_index), intent(out) :: idx
        logical, intent(out) :: ok
        logical, intent(in) :: standard,physical_units
        character, optional, intent(in) :: mask(:)
        class(macro_table), optional, intent(in) :: macros
        integer, allocatable :: events(:)
        integer :: m,k,counts(4)

        ok=.false.
        m=size(text)
        allocate(idx%ends(2*m+1),idx%kinds(2*m+1))
        k=scan_file(text,idx%ends,.true.,mask,idx%kinds)
        if (k<0) then
            write(error_unit,'(a,i0)') path//': scanner error at byte ', -k
            return
        end if
        if (standard) then
            call validate_extensions(path,text,idx%ends(:k),idx%kinds(:k),.not.present(mask),ok)
            if (.not.ok) return
        end if
        ! Each active token consumes a lexeme, each statement a token and
        ! each outline event a statement. No extra counting pass is needed.
        allocate(idx%lo(k),idx%hi(k),idx%stmt(k+1),idx%hash(k),events(k),idx%candidate(k))
        call index_lexemes(text,idx%lo,idx%hi,idx%stmt,idx%hash,events,idx%candidate,idx%ends(:k),idx%kinds(:k),counts)
        idx%tokens=counts(1)
        idx%statements=counts(2)
        idx%unit_headers=count(events(:counts(3))>0)
        idx%lexemes=counts(4)
        if (physical_units) call collect_units(text,idx%lo,idx%hi,idx%stmt(:idx%statements+1),events(:counts(3)),idx%units)
        ok=.true.
        if (present(macros)) call expand_source(path,text,idx%lo,idx%hi,idx%hash,idx%stmt(:idx%statements+1),macros,idx%view,ok)
    end subroutine
end module
