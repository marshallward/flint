module index_statistics
    use iso_fortran_env, only: int8, int64, real64, output_unit
    use bulk_scanner, only: inactive_bit, newline, space_gap, comment, directive, signature, folded_code
    use declarations, only: spelling, group_end
    use syntax, only: classify, statement
    implicit none
    private
    public :: metrics, measure, report_index

    type metrics
        integer(int64) :: bytes=0, lines=0, statements=0
        integer(int64) :: programs=0, modules=0, functions=0, subroutines=0, types=0, interfaces=0
        integer(int64) :: submodules=0, separate_procedures=0
        integer(int64) :: code=0, comments=0, blank=0, directives=0
        integer(int64) :: variables=0, parameters=0, arguments=0, components=0
    end type
contains
    subroutine measure(m,text,kinds,lo,hi,hash,stmt,events,extended)
        type(metrics), intent(out) :: m
        character, intent(in) :: text(:)
        integer(int8), intent(in) :: kinds(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),stmt(:),events(:)
        logical, intent(in) :: extended
        type(statement), allocatable :: items(:)
        integer :: j,t,s,p,n,last
        logical :: constant

        m%bytes = size(text)
        m%statements = size(stmt)-1
        m%lines = count(iand(kinds,inactive_bit-1_int8) == newline)
        if (size(text) > 0) then
            if (text(size(text)) /= achar(10) .and. text(size(text)) /= achar(13)) m%lines = m%lines+1
        end if
        do j = 1, size(events)
            t = events(j)
            if (t <= 0) cycle
            select case (spelling(text,lo,hi,t))
            case ('program')
                m%programs = m%programs+1
            case ('module')
                m%modules = m%modules+1
            case ('submodule')
                m%submodules = m%submodules+1
            case ('procedure')
                m%separate_procedures = m%separate_procedures+1
            case ('function')
                m%functions = m%functions+1
            case ('subroutine')
                m%subroutines = m%subroutines+1
            end select
        end do
        if (.not. extended) return
        call line_categories(m,kinds)
        call classify(text,lo,hi,hash,stmt,events,items)
        do s = 1, size(stmt)-1
            select case (items(s)%kind)
            case ('type')
                m%types = m%types+1
            case ('interface')
                m%interfaces = m%interfaces+1
            case ('declaration')
                p = items(s)%scope
                associate (decl => items(s)%decl)
                    n = size(decl%entities)
                    if (items(p)%kind == 'type') then
                        m%components = m%components+n
                        cycle
                    end if
                    constant = .false.
                    do j = 1, size(decl%attributes)
                        t = decl%attributes(j)%first
                        if (spelling(text,lo,hi,t) == 'parameter') constant = .true.
                    end do
                    if (constant) then
                        m%parameters = m%parameters+n
                        cycle
                    end if
                    last = 0
                    if (items(p)%kind == 'subroutine' .or. items(p)%kind == 'function') then
                        t = items(p)%name+1
                        if (t <= stmt(p+1)) then
                            if (spelling(text,lo,hi,t) == '(') last = group_end(text,lo,hi,t,stmt(p+1))
                        end if
                    end if
                    do j = 1, n
                        if (dummy(decl%entities(j)%tokens%first,items(p)%name+2,last-1)) then
                            m%arguments = m%arguments+1
                        else if (spelling(text,lo,hi,decl%spec%first) /= 'procedure') then
                            m%variables = m%variables+1
                        end if
                    end do
                end associate
            end select
        end do
    contains
        logical function dummy(name,first,finish)
            integer, intent(in) :: name,first,finish
            integer :: a,k
            dummy = .false.
            args: do a = first, finish
                if (hash(a) /= hash(name) .or. hi(a)-lo(a) /= hi(name)-lo(name)) cycle
                do k = 1, hi(a)-lo(a)
                    if (folded_code(text(lo(a)+k)) /= folded_code(text(lo(name)+k))) cycle args
                end do
                dummy = .true.
                return
            end do args
        end function
    end subroutine

    subroutine line_categories(m,kinds)
        type(metrics), intent(inout) :: m
        integer(int8), intent(in) :: kinds(:)
        integer :: j
        logical :: leading
        ! The first non-space lexeme decides the category, even in inactive code.
        leading = .true.
        do j = 1, size(kinds)
            select case (iand(kinds(j),inactive_bit-1_int8))
            case (newline)
                leading = .true.
                cycle
            case (space_gap,signature)
                cycle
            case (comment)
                if (leading) m%comments = m%comments+1
            case (directive)
                if (leading) m%directives = m%directives+1
            case default
                if (leading) m%code = m%code+1
            end select
            leading = .false.
        end do
        m%blank = m%lines-m%code-m%comments-m%directives
    end subroutine

    subroutine report_index(files,active,extended,json)
        type(metrics), intent(in) :: files(:)
        logical, intent(in) :: active,extended,json
        character(32) :: amount
        character(:), allocatable :: heading
        integer(int64) :: bytes

        if (json) write(output_unit,'(a)',advance='no') '{"active":'//trim(merge('true ','false',active))
        heading = 'Source'
        if (active) heading = 'Source (active branches; physical lines and size)'
        call row('Files','files',size(files,kind=int64))
        call row('Lines','lines',sum(files%lines))
        call row('Statements','statements',sum(files%statements))
        bytes = sum(files%bytes)
        if (json) then
            call row('Size','bytes',bytes)
        else
            if (bytes >= 1024**2) then
                write(amount,'(f28.1,a)') real(bytes,real64)/1024**2,' MiB'
            else if (bytes >= 1024) then
                write(amount,'(f28.1,a)') real(bytes,real64)/1024,' KiB'
            else
                write(amount,'(i30,a)') bytes,' B'
            end if
            print '(a)', '  Size'//amount(7:)
        end if
        heading = 'Structure'
        call row('Programs','programs',sum(files%programs))
        call row('Modules','modules',sum(files%modules))
        call row('Submodules','submodules',sum(files%submodules))
        call row('Separate procedures','separate_procedures',sum(files%separate_procedures))
        call row('Functions','functions',sum(files%functions))
        call row('Subroutines','subroutines',sum(files%subroutines))
        if (extended) then
            call row('Derived types','derived_types',sum(files%types))
            call row('Interfaces','interfaces',sum(files%interfaces))
            heading = 'Physical lines'
            call row('Code','code_lines',sum(files%code))
            call row('Comments','comment_lines',sum(files%comments))
            call row('Blank','blank_lines',sum(files%blank))
            call row('Preprocessor','preprocessor_lines',sum(files%directives))
            heading = 'Declarations'
            call row('Variables','variables',sum(files%variables))
            call row('Parameters','parameters',sum(files%parameters))
            call row('Dummy arguments','dummy_arguments',sum(files%arguments))
            call row('Type components','type_components',sum(files%components))
        end if
        if (json) print '(a)', '}'
    contains
        subroutine row(label,key,value)
            character(*), intent(in) :: label,key
            integer(int64), intent(in) :: value
            character(32) :: digits
            integer :: j
            if (json) then
                write(output_unit,'(a,i0)',advance='no') ',"'//key//'":',value
                return
            end if
            if (value == 0 .and. key /= 'files') return
            if (len(heading) > 0) then
                if (key /= 'files') print '(a)', ''
                print '(a)', heading
                heading = ''
            end if
            write(digits,'(i0)') value
            do j = len_trim(digits)-3, 1, -3
                digits = digits(:j)//','//trim(digits(j+1:))
            end do
            print '(a)', '  '//label//repeat(' ',max(2,30-len(label)-len_trim(digits)))//trim(digits)
        end subroutine
    end subroutine
end module
