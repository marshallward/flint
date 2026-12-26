! Attach measured positions to effect subjects in one semantic view.
module storage_association
    use semantic_views, only: semantic_source
    use syntax, only: statement
    use declarations, only: span
    use declared_types, only: declaration_lookup
    use flint_statements, only: stmt_equivalence,stmt_common
    use token_syntax, only: next_field
    use array_specs, only: sequence_size
    use storage_layouts, only: measure_storage,storage_member
    use flint_effects, only: effect_workspace,statement_effects,effect_subject,select_index,subscript_range
    implicit none
    private
    public :: storage_groups,locate_storage,select_element
contains
    subroutine storage_groups(v,items,names,work)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        class(declaration_lookup), intent(in) :: names
        type(effect_workspace), intent(inout) :: work
        integer, allocatable :: scopes(:)
        integer :: i,s,j,n
        if (work%storage_snapshot%matches(v%snapshot)) return
        work%storage_snapshot=v%snapshot
        if (allocated(work%groups)) deallocate(work%groups,work%layouts)
        do s=1,size(v%stmt)-1
            if (items(s)%kind/=stmt_equivalence.and.items(s)%kind/=stmt_common) cycle
            if (.not.allocated(scopes)) allocate(scopes(0:ubound(items,1)),source=0)
            scopes(items(s)%scope)=1
        end do
        if (.not.allocated(scopes)) return
        allocate(work%groups(size(v%hash)),source=0)
        allocate(work%layouts(sum(scopes)))
        n=0
        do s=1,ubound(scopes,1)
            if (scopes(s)==0) cycle
            n=n+1
            associate(layout=>work%layouts(n))
                call measure_storage(v,items,names,s,layout,selectors=.true.)
                if (.not.allocated(layout%objects)) cycle
                do i=1,size(layout%objects)
                    j=layout%objects(i)%token
                    work%groups(j)=n
                end do
            end associate
        end do
    end subroutine

    subroutine locate_storage(work,r,obj)
        type(effect_workspace), intent(in) :: work
        type(statement_effects), intent(in) :: r
        type(effect_subject), intent(inout) :: obj
        integer :: t,g,i,j,n,indices(15),remaining
        t=obj%root%declaration_token
        if (t<=0.or..not.allocated(work%groups)) return
        g=work%groups(t)
        if (g==0) return
        associate(layout=>work%layouts(g))
            i=layout%locate(t)
            associate(e=>layout%objects(i))
                obj%storage_group=t
                if (e%info%offset<0.or.obj%indirect.or.obj%alias/=0.or.obj%image/=0) return
                obj%storage_sequence=e%group
                do j=1,i-1
                    if (layout%objects(j)%group/=e%group.or.layout%objects(j)%info%offset/=e%info%offset) cycle
                    obj%storage_group=layout%objects(j)%token
                    exit
                end do
                if (.not.obj%selected) then
                    obj%storage_offset=e%info%offset
                    obj%storage_units=e%info%units
                    return
                end if
                if (.not.allocated(e%bounds)) return
                n=obj%last-obj%first+1
                if (n/=e%bounds%rank.or.n>size(indices)) return
                do j=1,n
                    associate(part=>r%selections(obj%first+j-1))
                        if (part%kind/=select_index.or.part%origin/=0.or.part%bounds%stride==0) return
                        indices(j)=part%bounds%lower
                    end associate
                end do
                remaining=sequence_size(n,e%bounds%extent,e%bounds%lower,indices(:n))
                if (remaining<=0) return
                obj%storage_offset=e%info%offset+e%info%units-remaining*e%width
                obj%storage_units=e%width
            end associate
        end associate
    end subroutine

    ! Invert array element order for an implied event. If the element
    ! was not written in the EQUIVALENCE list, leave its selector sites
    ! absent instead of borrowing tokens from a different element.
    subroutine select_element(v,e,offset,r,obj)
        type(semantic_source), intent(in) :: v
        type(storage_member), intent(in) :: e
        integer, intent(in) :: offset
        type(statement_effects), intent(inout) :: r
        type(effect_subject), intent(inout) :: obj
        type(span) :: field
        integer :: j,x,cursor,linear
        obj%storage_offset=e%info%offset+offset
        obj%storage_units=e%width
        if (.not.allocated(e%bounds)) return
        obj%first=r%nselections+1
        obj%selected=.true.
        obj%rank=0
        cursor=0
        if (offset==e%written_offset) then
            obj%tokens=span(e%site,e%subscripts%last+1)
            obj%token=e%site
            cursor=e%subscripts%first
        end if
        linear=offset/e%width
        do j=1,e%bounds%rank
            field=span()
            if (cursor>0) then
                if (.not.next_field(v,cursor,e%subscripts%last,field)) cursor=0
            end if
            x=e%bounds%lower(j)+mod(linear,e%bounds%extent(j))
            linear=linear/e%bounds%extent(j)
            call r%select_part(select_index,field%first,field%last)
            r%selections(r%nselections)%bounds=subscript_range(x,x,1)
        end do
        obj%last=r%nselections
    end subroutine
end module
