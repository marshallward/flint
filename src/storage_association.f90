! Equal starting positions in EQUIVALENCE sets. An element position is
! keyed by declaration and offset, never by matching subscript spellings.
module storage_association
    use semantic_views, only: semantic_source
    use syntax, only: statement
    use declarations, only: span
    use declared_types, only: declaration_lookup,entity_ref,declaration_facts,whole,floating,boolean, &
        is_pointer,is_allocatable,facts_for
    use flint_statements, only: stmt_equivalence,stmt_common
    use specification_syntax, only: equivalence_object,next_equivalence,next_storage_object
    use token_syntax, only: next_field
    use array_specs, only: literal_bound,element_count
    use flint_effects, only: effect_workspace,statement_effects,effect_subject,storage_element,select_index,subscript_range
    implicit none
    private
    public :: storage_groups,selected_position,select_element,numeric_unit
contains
    ! 19.5.3.2 paragraph 2(1). No processor byte-size assumptions.
    logical function numeric_unit(info)
        type(declaration_facts), intent(in) :: info
        numeric_unit=info%spec%default_kind.and.any(info%spec%category==[whole,floating,boolean]).and. &
            iand(info%attributes,ior(is_pointer,is_allocatable))==0
    end function

    integer function position(v,info,indices) result(offset)
        type(semantic_source), intent(in) :: v
        type(declaration_facts), intent(in) :: info
        integer, intent(in) :: indices(:)
        integer :: n,remaining
        offset=-1
        if (.not.numeric_unit(info).or.info%rank/=size(indices)) return
        n=element_count(v,info%shape,info%rank,upper_vector=info%upper_vector,lower_vector=info%lower_vector)
        if (n<=0) return
        remaining=element_count(v,info%shape,info%rank,indices,info%upper_vector,info%lower_vector)
        if (remaining>0) offset=n-remaining
    end function

    integer function element_key(work,base,offset) result(key)
        type(effect_workspace), intent(in) :: work
        integer, intent(in) :: base,offset
        integer :: j
        key=0
        do j=1,work%nelements
            associate(e=>work%elements(j))
                if (e%declaration/=base.or.e%offset/=offset) cycle
                key=e%key
                return
            end associate
        end do
    end function

    subroutine storage_groups(v,items,names,work)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        class(declaration_lookup), intent(in) :: names
        type(effect_workspace), intent(inout) :: work
        type(equivalence_object) :: object
        type(entity_ref) :: ref
        type(span) :: group
        integer :: s,cursor,k,t,first,a,b,scope
        if (work%storage_snapshot%matches(v%snapshot)) return
        work%storage_snapshot=v%snapshot
        work%nelements=0
        if (allocated(work%storage_scope)) deallocate(work%storage_scope)
        if (allocated(work%groups)) deallocate(work%groups,work%group_members)
        do s=1,size(v%stmt)-1
            if (items(s)%kind/=stmt_equivalence.and.items(s)%kind/=stmt_common) cycle
            scope=items(s)%scope
            if (.not.allocated(work%storage_scope)) allocate(work%storage_scope(0:ubound(items,1)),source=.false.)
            work%storage_scope(scope)=.true.
            if (items(s)%kind==stmt_common) cycle
            if (.not.allocated(work%groups)) allocate(work%groups(size(v%hash)),source=0)
            cursor=items(s)%code+1
            do while(next_equivalence(v,cursor,v%stmt(s+1),group))
                first=0
                k=group%first+1
                do while(next_storage_object(v,k,group%last-1,object))
                    t=object%tokens%first
                    ref=names%find(v%text,v%lo,v%hi,v%hash,t,scope,.false.)
                    t=ref%name
                    if (t==0) cycle
                    if (work%groups(t)==0) work%groups(t)=t
                    if (object%count/=0) then
                        t=register_element()
                        if (t==0) cycle
                    end if
                    if (first==0) first=t
                    a=representative(first)
                    b=representative(t)
                    work%groups(max(a,b))=min(a,b)
                end do
            end do
        end do
        if (.not.allocated(work%groups)) return
        allocate(work%group_members(count(work%groups/=0)))
        k=0
        do t=1,size(work%groups)
            if (work%groups(t)==0) cycle
            work%groups(t)=representative(t)
            k=k+1
            work%group_members(k)=t
        end do
    contains
        integer function representative(token) result(p)
            integer, intent(in) :: token
            p=token
            do while(work%groups(p)/=p)
                p=work%groups(p)
            end do
        end function

        integer function register_element() result(key)
            type(storage_element), allocatable :: more(:)
            type(declaration_facts) :: info
            type(span) :: field
            integer :: j,n,indices(15),offset
            key=0
            if (object%count/=1.or.ref%entity<=0) return
            j=object%selectors(1)%first
            n=0
            do while(next_field(v,j,object%selectors(1)%last,field))
                if (n==size(indices)) return
                n=n+1
                if (.not.literal_bound(v,field,indices(n))) return
            end do
            if (j/=0) return
            info=facts_for(v,items,ref,names)
            offset=position(v,info,indices(:n))
            if (offset<0) return
            key=element_key(work,ref%name,offset)
            if (key/=0) return
            if (.not.allocated(work%elements)) allocate(work%elements(8))
            if (work%nelements==size(work%elements)) then
                allocate(more(2*work%nelements))
                more(:work%nelements)=work%elements
                call move_alloc(more,work%elements)
            end if
            key=object%tokens%first
            work%nelements=work%nelements+1
            work%elements(work%nelements)=storage_element(ref%name,offset,key,object%selectors(1))
            work%groups(key)=merge(ref%name,key,offset==0)
        end function
    end subroutine

    integer function selected_position(v,info,work,r,obj) result(group)
        type(semantic_source), intent(in) :: v
        type(declaration_facts), intent(in) :: info
        type(effect_workspace), intent(in) :: work
        type(statement_effects), intent(in) :: r
        type(effect_subject), intent(in) :: obj
        integer :: indices(15),i,n,key,offset
        group=0
        n=obj%last-obj%first+1
        if (n<1.or.n>size(indices).or.obj%alias/=0.or.obj%indirect) return
        do i=1,n
            associate(part=>r%selections(obj%first+i-1))
                if (part%kind/=select_index.or.part%origin/=0.or.part%bounds%stride==0) return
                indices(i)=part%bounds%lower
            end associate
        end do
        offset=position(v,info,indices(:n))
        if (offset==0) then
            group=work%groups(obj%root%declaration_token)
        else if (offset>0) then
            key=element_key(work,obj%root%declaration_token,offset)
            if (key>0) group=work%groups(key)
        end if
    end function

    ! Preserve the written selector from the EQUIVALENCE statement on
    ! an implicit event. Never describe a single unit as the whole array.
    subroutine select_element(v,e,r,obj)
        type(semantic_source), intent(in) :: v
        type(storage_element), intent(in) :: e
        type(statement_effects), intent(inout) :: r
        type(effect_subject), intent(inout) :: obj
        type(span) :: field
        integer :: j,x
        obj%first=r%nselections+1
        obj%selected=.true.
        obj%rank=0
        obj%tokens=span(e%key,e%subscripts%last+1)
        obj%token=e%key
        j=e%subscripts%first
        do while(next_field(v,j,e%subscripts%last,field))
            if (.not.literal_bound(v,field,x)) exit
            call r%select_part(select_index,field%first,field%last)
            r%selections(r%nselections)%bounds=subscript_range(x,x,1)
        end do
        obj%last=r%nselections
    end subroutine
end module
