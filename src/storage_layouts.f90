! 19.5.3.2. Coordinates count storage units in sequence order, never
! bytes. Only identities in the originating view may use member tokens.
module storage_layouts
    use iso_fortran_env, only: int64
    use semantic_views, only: semantic_source
    use syntax, only: statement
    use declarations, only: span
    use declared_types, only: entity_ref,declaration_facts,declaration_lookup,is_pointer,is_allocatable, &
        whole,floating,boolean,cmplx_type,string_type,derived,declared_entity,is_target
    use array_characteristics, only: array_info
    use array_values, only: resolved_facts
    use array_specs, only: sequence_size,literal_bound
    use attribute_inquiries, only: scope_evidence,attribute_info
    use specification_syntax, only: equivalence_object,next_equivalence,next_storage_object
    use token_syntax, only: next_field,separator,closing
    use procedure_headers, only: language_binding
    use flint_lexical, only: lexical_form,describe_atom,character_rule
    use flint_statements, only: stmt_equivalence,stmt_common,stmt_program,stmt_module,stmt_submodule, &
        stmt_sequence,stmt_declaration,stmt_bind
    use attribute_objects, only: object_list,attribute_object,read_objects
    use bulk_scanner, only: lower
    use project_names, only: names
    implicit none
    private
    public :: storage_info,storage_layout,measure_storage,storage_member
    integer, parameter, public :: numeric_storage=1,character_storage=2
    type storage_info
        integer :: unit=0,offset=-1,units=-1,total=-1,peers=0
        logical :: common=.false.,blank_common=.false.,saved=.false.,incomplete=.true.
        logical :: layout_conflict=.false.,size_conflict=.false.,unit_conflict=.false.,save_conflict=.false.
        logical :: bind_conflict=.false.,target_conflict=.false.
    end type
    type block_label
        integer :: site=0
        character(:), allocatable :: value
    end type
    type storage_member
        integer :: token=0,group=0,block=0
        integer :: width=0,category=0
        logical :: target=.false.
        type(array_info), allocatable :: bounds
        integer :: written_offset=-1,site=0
        type(span) :: subscripts
        type(storage_info) :: info
    end type
    type storage_layout
        type(storage_member), allocatable :: objects(:)
        type(names), private :: blocks
        type(block_label), allocatable, private :: labels(:)
        logical, private :: implicit_save=.false.
    contains
        procedure :: locate
        procedure :: describe
        procedure :: compare
    end type
    ! Temporary displacements from a member to its parent. A COMMON list
    ! anchors its first member; a free equivalence group starts at its
    ! smallest coordinate.
    type position
        integer :: parent=0,width=0,rank=0
        integer(int64) :: delta=0,minimum=0,finish=0
        logical :: conflict=.false.,missing=.false.,started=.false.
        type(array_info) :: shape
    end type
contains
    integer function locate(self,t) result(index)
        class(storage_layout), intent(in) :: self
        integer, intent(in) :: t
        integer :: i
        index=0
        if (.not.allocated(self%objects)) return
        do i=1,size(self%objects)
            if (self%objects(i)%token/=t) cycle
            index=i
            return
        end do
    end function

    function describe(self,index) result(info)
        class(storage_layout), intent(in) :: self
        integer, intent(in) :: index
        type(storage_info) :: info
        if (index>0) info=self%objects(index)%info
    end function

    ! Compare the selected block with a peer, without reading peer tokens.
    ! Member boundaries can differ: compare intersecting runs of units.
    subroutine compare(self,index,peer,info)
        class(storage_layout), intent(in) :: self
        integer, intent(in) :: index
        type(storage_layout), intent(in) :: peer
        type(storage_info), intent(inout) :: info
        integer :: b,c,i,j
        logical :: first
        b=self%objects(index)%block
        if (b==0) return
        c=peer%blocks%locate(self%blocks%list(b)%value)
        if (c==0) return
        associate(x=>self%labels(b),y=>peer%labels(c))
            if ((x%site/=0).neqv.(y%site/=0)) then
                info%bind_conflict=.true.
            else if (x%site/=0) then
                if (allocated(x%value).and.allocated(y%value)) then
                    if (x%value/=y%value) info%bind_conflict=.true.
                else
                    info%incomplete=.true.
                end if
            end if
        end associate
        first=.true.
        do i=1,size(peer%objects)
            if (peer%objects(i)%block/=c) cycle
            associate(y=>peer%objects(i)%info)
                if (first) then
                    first=.false.
                    info%peers=info%peers+1
                    info%incomplete=info%incomplete.or.y%incomplete
                    if (.not.info%blank_common.and.info%total>=0.and.y%total>=0) then
                        if (info%total/=y%total) info%size_conflict=.true.
                    end if
                    if (.not.self%implicit_save.and..not.peer%implicit_save.and..not.info%blank_common) then
                        if (info%saved.neqv.y%saved) info%save_conflict=.true.
                    end if
                end if
                if (y%offset<0.or.y%units<=0) cycle
                do j=1,size(self%objects)
                    if (self%objects(j)%block/=b) cycle
                    associate(x=>self%objects(j)%info)
                        if (x%offset<0.or.x%units<=0) cycle
                        if (x%offset>=y%offset+y%units.or.y%offset>=x%offset+x%units) cycle
                        if (x%unit/=y%unit) info%unit_conflict=.true.
                        associate(l=>self%objects(j),r=>peer%objects(i))
                            if (l%target.neqv.r%target) info%target_conflict=.true.
                            if (l%target.and.r%target) then
                                if (l%category/=r%category.or.l%width/=r%width) info%target_conflict=.true.
                                if (l%category==derived.and.r%category==derived) info%incomplete=.true.
                            end if
                        end associate
                    end associate
                end do
            end associate
        end do
    end subroutine

    ! 18.9.2: fold the default label only. NAME= is case sensitive.
    subroutine binding_label(v,s,first,key,label)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: s,first
        character(*), intent(in) :: key
        type(block_label), intent(inout) :: label
        type(span) :: name
        type(lexical_form) :: form
        integer :: last,j,n,k
        character(:), allocatable :: value
        last=closing(v,first+1,v%stmt(s+1))
        if (.not.language_binding(v,first,last,name)) return
        if (name%first==0) then
            label%value=key
        else if (name%first==name%last) then
            call describe_atom(v%text,v%lo,v%hi,name%first,name%last,form)
            if (form%rule/=character_rule) return
            j=v%lo(form%body%token)+form%body%first
            last=v%lo(form%body%token)+form%body%last
            k=j-1
            allocate(character(last-j+1)::value)
            n=0
            do while(j<=last)
                n=n+1
                value(n:n)=v%text(j)
                if (v%text(j)==v%text(k)) j=j+1
                j=j+1
            end do
            label%value=trim(adjustl(value(:n)))
        end if
    end subroutine

    ! 7.5.2.3 and 19.5.3.2. A numeric or character SEQUENCE type
    ! contributes its ultimate components in declaration order.
    recursive subroutine element_width(v,st,lookup,scope,facts,unit,width,budget,depth)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:)
        class(declaration_lookup), intent(in) :: lookup
        integer, intent(in) :: scope,depth
        type(declaration_facts), intent(in) :: facts
        integer, intent(out) :: unit,width
        integer, intent(inout) :: budget
        type(entity_ref) :: def,component
        type(declaration_facts) :: part
        type(array_info) :: bounds
        integer :: s,k,t,w,n,kind,sequence_unit
        integer(int64) :: total
        unit=0
        width=0
        if (iand(facts%attributes,ior(is_pointer,is_allocatable))/=0) return
        if (facts%spec%category==derived) then
            t=facts%spec%type_name
            if (t==0.or.depth>=24) return
            def=lookup%find(v%text,v%lo,v%hi,v%hash,t,scope,.true.,derived=.true.)
            t=def%statement
            if (t<=0) return
            if (st(t)%closing<=t) return
            if (.not.any(st(t+1:st(t)%closing-1)%kind==stmt_sequence)) return
            total=0
            sequence_unit=0
            do s=t+1,st(t)%closing-1
                if (st(s)%scope/=t.or.st(s)%kind/=stmt_declaration) cycle
                if (.not.allocated(st(s)%decl)) return
                do k=1,size(st(s)%decl%entities)
                    if (budget<=0) return
                    budget=budget-1
                    component=declared_entity(st,s,k)
                    call resolved_facts(v,st,lookup,component,part,bounds)
                    call element_width(v,st,lookup,t,part,kind,w,budget,depth+1)
                    if (kind==0.or.(sequence_unit/=0.and.sequence_unit/=kind)) return
                    sequence_unit=kind
                    n=1
                    if (part%rank/=0) n=sequence_size(part%rank,bounds%extent,bounds%lower)
                    if (n<0) return
                    total=total+int(w,int64)*n
                    if (total>huge(width)) return
                end do
            end do
            unit=sequence_unit
            width=int(total)
        else if (facts%spec%default_kind) then
            select case(facts%spec%category)
            case(whole,floating,boolean)
                unit=numeric_storage
                width=1
            case(cmplx_type)
                unit=numeric_storage
                width=2
            case(string_type)
                width=facts%spec%char_length
                if (width>=0) unit=character_storage
            end select
        else if (facts%spec%double_precision.and.facts%spec%category==floating) then
            unit=numeric_storage
            width=2
        end if
    end subroutine

    subroutine measure_storage(v,st,lookup,scope,layout,selectors)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:)
        class(declaration_lookup), intent(in) :: lookup
        integer, intent(in) :: scope
        type(storage_layout), intent(out) :: layout
        logical, optional, intent(in) :: selectors
        type(scope_evidence) :: evidence
        type(attribute_info) :: a
        type(declaration_facts) :: facts
        type(entity_ref) :: ref
        type(position), allocatable :: pos(:)
        type(object_list) :: list
        type(attribute_object) :: object
        type(equivalence_object) :: eq
        type(span) :: group
        integer :: i,j,n,s,k,t,r,first,last,cursor,anchor,b,offset,base,budget
        integer, allocatable :: start(:)
        integer(int64), allocatable :: sizes(:)
        integer(int64) :: x,y
        logical :: missing,retain
        retain=.false.
        if (present(selectors)) retain=selectors
        if (scope<=0) return
        call evidence%collect(v,st,lookup,scope)
        n=evidence%storage_count()
        if (n==0) return
        allocate(layout%objects(n),pos(n),layout%labels(n))
        layout%implicit_save=any(st(scope)%kind==[stmt_program,stmt_module,stmt_submodule])
        missing=.false.
        do i=1,n
            call evidence%storage_member(i,s,k)
            a=evidence%describe(v,st,lookup,s,k)
            ref=lookup%find(v%text,v%lo,v%hi,v%hash,a%name,scope,.false.)
            pos(i)%parent=i
            call resolved_facts(v,st,lookup,ref,facts,pos(i)%shape)
            associate(e=>layout%objects(i),p=>pos(i))
                e%token=a%name
                e%target=iand(facts%attributes,is_target)/=0
                e%info%saved=a%saved
                e%info%blank_common=a%blank_common
                e%info%common=a%common_name/=0.or.a%blank_common
                if (a%common_name/=0) then
                    t=a%common_name
                    call layout%blocks%add(lower(transfer(v%text(v%lo(t)+1:v%hi(t)),repeat(' ',v%hi(t)-v%lo(t)))),e%block)
                    layout%labels(e%block)%site=a%common_bind
                else if (a%blank_common) then
                    call layout%blocks%add('',e%block)
                end if
                p%missing=a%incomplete.or.a%violates(8122).or.a%violates(8123).or. &
                    a%violates(8110).or.a%violates(8112)
                p%rank=facts%rank
                budget=512
                call element_width(v,st,lookup,scope,facts,e%info%unit,p%width,budget,0)
                e%width=p%width
                e%category=facts%spec%category
                if (retain.and.p%rank>0) allocate(e%bounds,source=p%shape)
                j=1
                if (p%rank/=0) j=sequence_size(p%rank,p%shape%extent,p%shape%lower)
                x=int(j,int64)*p%width
                if (j>=0.and.e%info%unit/=0.and.x<=huge(0)) e%info%units=int(x)
                if (e%info%units<0) p%missing=.true.
            end associate
        end do
        allocate(start(layout%blocks%n),source=0)
        allocate(sizes(layout%blocks%n),source=0_int64)
        first=scope+1
        if (scope>=size(v%stmt)) first=1
        last=st(scope)%closing-1
        if (last<0) last=size(v%stmt)-1
        do s=first,last
            if (st(s)%scope/=scope) cycle
            select case(st(s)%kind)
            case(stmt_bind)
                do b=1,layout%blocks%n
                    t=layout%labels(b)%site
                    if (t<=v%stmt(s).or.t>v%stmt(s+1)) cycle
                    call binding_label(v,s,st(s)%code,layout%blocks%list(b)%value,layout%labels(b))
                end do
            case(stmt_common)
                list=read_objects(v,st(s),s)
                do while(list%next(v,object))
                    i=member(object%name)
                    if (i==0) cycle
                    b=layout%objects(i)%block
                    if (b==0) cycle
                    if (start(b)==0) start(b)=i
                    call join(start(b),i,sizes(b))
                    sizes(b)=sizes(b)+max(0,layout%objects(i)%info%units)
                end do
                if (.not.list%complete()) missing=.true.
            case(stmt_equivalence)
                cursor=st(s)%code+1
                do while(next_equivalence(v,cursor,v%stmt(s+1),group))
                    k=group%first+1
                    anchor=0
                    base=0
                    do while(next_storage_object(v,k,group%last-1,eq))
                        i=member(eq%tokens%first)
                        if (i==0) cycle
                        offset=displacement(i,eq)
                        if (offset<0) pos(i)%missing=.true.
                        if (retain.and.eq%count==1.and.pos(i)%rank>0.and.offset>=0) then
                            layout%objects(i)%site=eq%tokens%first
                            layout%objects(i)%written_offset=offset
                            layout%objects(i)%subscripts=eq%selectors(1)
                        end if
                        if (anchor==0) then
                            anchor=i
                            base=offset
                        else
                            if (layout%objects(i)%info%unit/=layout%objects(anchor)%info%unit) then
                                if (min(layout%objects(i)%info%unit,layout%objects(anchor)%info%unit)>0) &
                                    pos(i)%conflict=.true.
                            end if
                            call join(anchor,i,int(base,int64)-offset)
                        end if
                    end do
                end do
            end select
        end do
        do i=1,n
            call root(i,r,x)
            layout%objects(i)%group=layout%objects(r)%token
            associate(p=>pos(r))
                p%missing=p%missing.or.pos(i)%missing.or.missing
                p%conflict=p%conflict.or.pos(i)%conflict
                if (.not.p%started) p%minimum=x
                p%started=.true.
                p%minimum=min(x,p%minimum)
                p%finish=max(p%finish,x+layout%objects(i)%info%units)
            end associate
        end do
        do b=1,size(start)
            if (start(b)==0) cycle
            call root(start(b),r,y)
            if (pos(r)%minimum<y.and..not.pos(r)%missing) pos(r)%conflict=.true.
        end do
        do i=1,n
            call root(i,r,x)
            associate(p=>pos(r),info=>layout%objects(i)%info)
                info%layout_conflict=p%conflict
                if (p%missing.or.p%conflict.or.p%finish-p%minimum>huge(0)) cycle
                info%offset=int(x-p%minimum)
                info%total=int(p%finish-p%minimum)
                info%incomplete=.false.
            end associate
        end do
    contains
        integer function member(token) result(m)
            integer, intent(in) :: token
            type(entity_ref) :: obj
            obj=lookup%find(v%text,v%lo,v%hi,v%hash,token,scope,.false.)
            m=layout%locate(obj%name)
            if (m==0) missing=.true.
        end function
        subroutine root(m,parent,delta)
            integer, intent(in) :: m
            integer, intent(out) :: parent
            integer(int64), intent(out) :: delta
            parent=m
            delta=0
            do while(parent/=pos(parent)%parent)
                delta=delta+pos(parent)%delta
                parent=pos(parent)%parent
            end do
        end subroutine
        subroutine join(left,right,distance)
            integer, intent(in) :: left,right
            integer(int64), intent(in) :: distance
            integer :: l,h
            integer(int64) :: u,w
            call root(left,l,u)
            call root(right,h,w)
            if (l==h) then
                if (u+distance/=w.and..not.pos(l)%missing) pos(l)%conflict=.true.
            else
                pos(h)%parent=l
                pos(h)%delta=u+distance-w
                pos(l)%missing=pos(l)%missing.or.pos(h)%missing
            end if
        end subroutine
        integer function displacement(m,item) result(d)
            integer, intent(in) :: m
            type(equivalence_object), intent(in) :: item
            integer :: axis,indices(15),remaining,h,l,colon,lo,hi
            type(span) :: field
            d=0
            if (item%count==0) return
            d=-1
            associate(p=>pos(m),info=>layout%objects(m)%info)
                if (p%missing) return
                h=1
                if (p%rank>0) then
                    l=item%selectors(1)%first
                    axis=0
                    do while(next_field(v,l,item%selectors(1)%last,field))
                        if (axis==15) return
                        axis=axis+1
                        if (.not.literal_bound(v,field,indices(axis))) return
                    end do
                    if (l/=0.or.axis/=p%rank) return
                    remaining=sequence_size(axis,p%shape%extent,p%shape%lower,indices(:axis))
                    if (remaining<=0) return
                    d=info%units-remaining*p%width
                    if (item%count==1) return
                    h=2
                else
                    d=0
                end if
                l=d
                d=-1
                if (info%unit/=character_storage.or.item%count/=h) return
                field=item%selectors(h)
                colon=separator(v,field%first,field%last,':')
                if (colon<field%first.or.colon>field%last) return
                lo=1
                if (colon>field%first) then
                    if (.not.literal_bound(v,span(field%first,colon-1),lo)) return
                end if
                hi=p%width
                if (colon<field%last) then
                    if (.not.literal_bound(v,span(colon+1,field%last),hi)) return
                end if
                if (lo>=1.and.lo<=hi.and.hi<=p%width) d=l+(lo-1)
            end associate
        end function
    end subroutine
end module
