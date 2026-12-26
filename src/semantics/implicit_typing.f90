! 8.7 paragraphs 2-4. Ask only after local, host, USE, construct and
! statement entities have had their opportunity to supply an identity.
module implicit_typing
    use bulk_scanner, only: folded_code
    use semantic_views, only: semantic_source
    use syntax, only: statement
    use symbols, only: local_names
    use declarations, only: span, spelling, same_name
    use declared_types, only: type_specification,read_specification,whole,floating,derived,entity_ref
    use statement_forms, only: statement_form,read_form
    use flint_statements, only: stmt_program,stmt_module,stmt_function,stmt_subroutine,stmt_block, &
        stmt_assignment,stmt_implicit,stmt_interface
    implicit none
    private
    public :: implicit_scalar
contains
    function implicit_scalar(v,st,names,scope,t,owner) result(spec)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:)
        type(local_names), intent(in) :: names
        integer, intent(in) :: scope,t
        integer, intent(out) :: owner
        type(type_specification) :: spec
        type(entity_ref) :: other
        type(span) :: selected,written,mapping
        type(statement_form) :: form
        integer :: p,j,i,a,lo,hi,letter
        logical :: assigned,disabled,external_only

        owner=0
        if (scope==0) return
        letter=initial(t)
        if (letter==0) return
        ! Without positive evidence for a scalar object a missing import,
        ! undeclared procedure or unparsed declaration could be mistaken
        ! for a default real. Never synthesize a source identity.
        assigned=.false.
        p=scope
        do while(p>0)
            select case(st(p)%kind)
            case(stmt_program,stmt_module,stmt_function,stmt_subroutine,stmt_block)
            case default
                return
            end select
            disabled=.false.
            selected=span()
            j=names%implicit_source(p)
            do while(j/=0)
                select case(st(j)%kind)
                case(stmt_assignment)
                    a=st(j)%code
                    if (same_name(v%text,v%lo,v%hi,v%hash,a,t)) then
                        if (p/=scope) return ! possible implicit host entity
                        assigned=.true.
                    end if
                case(stmt_implicit)
                    if (owner==0) then
                        call read_form(v,st,j,form)
                        if (.not.form%complete.or.form%count==0) return
                        if (form%parts(1)%role=='none') then
                            external_only=form%count==2
                            if (external_only) external_only=spelling(v%text,v%lo,v%hi, &
                                form%parts(2)%tokens%first)=='external'
                            if (.not.external_only) disabled=.true.
                        else
                            do i=1,form%count
                                associate(part=>form%parts(i))
                                    if (part%rule==867) written=part%value
                                    if (part%rule/=868) cycle
                                    lo=initial(part%tokens%first)
                                    hi=initial(part%tokens%last)
                                    if (lo==0.or.hi<lo.or.(lo==hi.and.part%tokens%first/=part%tokens%last)) return
                                    if (letter<lo.or.letter>hi) cycle
                                    if (selected%first/=0) return
                                    selected=written
                                end associate
                            end do
                        end if
                    end if
                case default
                    ! An unrestricted USE or unexpanded INCLUDE may supply
                    ! this name, even if the local lookup missed it.
                    return
                end select
                j=names%implicit_source(j)
            end do
            if (.not.assigned.or.disabled) return
            if (selected%first/=0) then
                owner=p
                mapping=selected
            end if
            if (st(st(p)%scope)%kind==stmt_interface) exit
            p=st(p)%scope
        end do
        other=names%find(v%text,v%lo,v%hi,v%hash,t,scope,.true.,procedures=.true.)
        if (other%name/=0) return
        if (owner==0) then
            owner=scope
            spec%category=merge(whole,floating,letter>=9.and.letter<=14)
            spec%default_kind=.true.
        else
            spec=read_specification(v,mapping%first,mapping%last)
            if (spec%category==derived) spec=type_specification()
        end if
    contains
        integer function initial(token) result(index)
            integer, intent(in) :: token
            index=folded_code(v%text(v%lo(token)+1))-iachar('a')+1
            if (index<1.or.index>26) index=0
        end function
    end function
end module
