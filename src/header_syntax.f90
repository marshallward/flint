! Direct inquiries on classified unit, interface and procedure headers.
module header_syntax
    use declarations, only: span, keyword_length
    use token_syntax, only: token_word, closing
    use semantic_views, only: semantic_source
    use syntax, only: statement
    use procedure_headers, only: header_spec, read_procedure_header, name_list
    use scope_syntax, only: statement_candidate
    use flint_statements, only: stmt_assignment, stmt_entry, stmt_function, stmt_interface, stmt_module, &
        stmt_procedure, stmt_program, stmt_submodule, stmt_subroutine, stmt_type
    implicit none
    private
    public :: header_spec, read_header
contains
    ! Primary token spans for unit and procedure headers. R1547 shares
    ! its syntax with assignment: retain that ambiguity for callers.
    subroutine read_header(v,st,s,h)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:)
        integer, intent(in) :: s
        type(header_spec), intent(out) :: h
        integer :: a, b, t, r, kind

        associate(item=>st(s))
            a=item%code
            b=v%stmt(s+1)
            if (a>b) return
            kind=item%kind
            h%name=item%name
            select case(kind)
            case (stmt_program, stmt_module, stmt_submodule)
                h%rule=1402
                if (kind == stmt_module) h%rule = 1405
                if (kind == stmt_submodule) then
                    h%rule=1417
                    if (b/=a+4.and.b/=a+6) return
                    if (word(a+1)/='('.or.word(b-1)/=')'.or.v%hash(a+2)==0) return
                    h%ancestor=a+2
                    if (b==a+6) then
                        if (word(a+3)/=':'.or.v%hash(a+4)==0) return
                        h%parent=a+4
                    end if
                else if (b/=a+1) then
                    return
                end if
                h%complete=h%name==b.and.v%hash(b)/=0
                return
            case (stmt_interface)
                h%rule=1503
                h%name=0
                if (word(a)=='abstract') then
                    h%complete=b==a+1
                else if (a==b) then
                    h%complete=.true.
                else
                    h%generic=span(a+1,b)
                    if (b==a+1) h%name=b
                    h%complete=v%hash(a+1)/=0.and.(b==a+1.or.ending(a+2)==b)
                end if
                return
            case (stmt_procedure)
                if (st(item%scope)%kind == stmt_type) then
                    call binding_header()
                    return
                end if
                if (item%name>0.and.item%closing>0) then
                    h%rule=1542
                    h%complete=h%name==b
                    return
                end if
                if (word(a)=='module') a=a+1
                if (word(a)/='procedure') return
                t=a+1
                if (word(t)=='::') t=t+1
                if (t>b) return
                h%rule=1506
                h%arguments=span(t,b)
                h%complete = name_list(v, t, b, .false.)
                return
            case (stmt_function, stmt_subroutine, stmt_entry)
                call read_procedure_header(v, item, s, h)
            case (stmt_assignment)
                if (.not.statement_candidate(v,st,s,r)) return
                h%rule=1547
                h%candidate=.true.
                h%name=a
                h%arguments=span(a+1,r)
                h%body=span(r+2,b)
                h%complete=.true.
                return
            case default
                return
            end select
        end associate
    contains
        subroutine binding_header()
            integer :: j, t, r
            h%rule=749
            t=a+1
            if (word(t)=='(') then
                r=ending(t)
                if (r/=t+2) return
                h%generic=span(t+1,t+1)
                t=r+1
            end if
            if (word(t)==',') then
                j=t
                do while(t<=b)
                    if (word(t)=='::') exit
                    t=t+1
                end do
                if (t<=j+1.or.t>b) return
                h%prefix=span(j+1,t-1)
            end if
            if (word(t)=='::') t=t+1
            if (t>b) return
            h%arguments=span(t,b)
            do
                if (t>b) return
                if (v%hash(t)==0) return
                t=t+1
                if (word(t)=='=>') then
                    if (t>=b.or.word(h%arguments%first-1)/='::') return
                    if (v%hash(t+1)==0) return
                    t=t+2
                end if
                if (t>b) exit
                if (word(t)/=',') return
                t=t+1
            end do
            h%complete=.true.
        end subroutine binding_header

        function word(i) result(w)
            integer, intent(in) :: i
            character(keyword_length) :: w
            w = token_word(v,i,b)
        end function

        integer function ending(i)
            integer, intent(in) :: i
            ending = 0
            if (word(i) == '(') ending = closing(v,i,b)
        end function
    end subroutine read_header
end module header_syntax
