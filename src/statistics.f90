module index_statistics
    use flint_statements, only: stmt_function, stmt_module, stmt_procedure, stmt_program, stmt_submodule, stmt_subroutine
    use iso_fortran_env, only: int8, int64
    use bulk_scanner, only: inactive_bit, newline, space_gap, comment, directive, signature
    use declarations, only: span
    use declared_types, only: argument_lists, declared_entity, entity_role, component_role, parameter_role, dummy_role, object_role
    use syntax, only: classify, statement, unit
    use flint_statements, only: stmt_declaration, stmt_interface, stmt_type
    implicit none
    private
    public :: metrics, measure

    type metrics
        integer(int64) :: bytes=0, lines=0, statements=0
        integer(int64) :: programs=0, modules=0, functions=0, subroutines=0, types=0, interfaces=0
        integer(int64) :: submodules=0, separate_procedures=0
        integer(int64) :: code=0, comments=0, blank=0, directives=0
        integer(int64) :: variables=0, parameters=0, arguments=0, components=0
    end type
contains
    subroutine measure(m,text,kinds,lo,hi,hash,stmt,units,extended,raw)
        character, intent(in) :: raw(:)
        type(metrics), intent(out) :: m
        character, intent(in) :: text(:)
        integer(int8), intent(in) :: kinds(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),stmt(:)
        type(unit), intent(in) :: units(:)
        logical, intent(in) :: extended
        type(statement), allocatable :: items(:)
        type(span), allocatable :: args(:)
        integer :: j,s

        m%bytes = size(raw)
        m%statements = size(stmt)-1
        m%lines = count(iand(kinds,inactive_bit-1_int8) == newline)
        if (size(raw) > 0) then
            if (raw(size(raw)) /= achar(10) .and. raw(size(raw)) /= achar(13)) m%lines = m%lines+1
        end if
        do j = 1, size(units)
            select case (units(j)%kind)
            case (stmt_program)
                m%programs = m%programs+1
            case (stmt_module)
                m%modules = m%modules+1
            case (stmt_submodule)
                m%submodules = m%submodules+1
            case (stmt_procedure)
                m%separate_procedures = m%separate_procedures+1
            case (stmt_function)
                m%functions = m%functions+1
            case (stmt_subroutine)
                m%subroutines = m%subroutines+1
            end select
        end do
        if (.not. extended) return
        call line_categories(m,kinds)
        call classify(text,lo,hi,hash,stmt,units,items)
        call argument_lists(text,lo,hi,stmt,items,args)
        do s = 1, size(stmt)-1
            select case (items(s)%kind)
            case (stmt_type)
                m%types = m%types+1
            case (stmt_interface)
                m%interfaces = m%interfaces+1
            case (stmt_declaration)
                do j=1,size(items(s)%decl%entities)
                    select case(entity_role(text,lo,hi,hash,items,args,declared_entity(items,s,j)))
                    case (component_role)
                        m%components=m%components+1
                    case (parameter_role)
                        m%parameters=m%parameters+1
                    case (dummy_role)
                        m%arguments=m%arguments+1
                    case (object_role)
                        m%variables=m%variables+1
                    end select
                end do
            end select
        end do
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

end module
