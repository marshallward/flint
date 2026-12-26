! Project local declaration evidence once per queried scope. Retain
! view-local identities, never a borrowed interface or runtime state.
module local_lifetimes
    use iso_fortran_env, only: int16
    use semantic_views, only: semantic_source
    use macro_records, only: snapshot_id,initial_snapshot
    use syntax, only: statement
    use declarations, only: attr_pointer,attr_intrinsic,attr_external,attr_codimension
    use attribute_inquiries, only: scope_evidence,attribute_info
    use declared_types, only: declaration_lookup,entity_ref,declaration_facts,is_constant,is_pointer, &
        is_allocatable,is_optional,is_procedure,derived,string_type,intent_out
    use array_values, only: resolved_facts
    use array_characteristics, only: array_info
    use procedure_interfaces, only: procedure_interface
    use type_facts, only: selector
    implicit none
    private
    public :: lifetime_cache
    type local_object
        integer :: token=0,category=0,rank=0,definition=0
        integer(int16) :: attributes=0
        logical :: coarray=.false.,possible=.false.,out_dummy=.false.,automatic_empty=.false.
    end type
    type scope_range
        integer :: first=0,last=0
        logical :: incomplete=.false.,storage=.false.
    end type
    type lifetime_cache
        type(snapshot_id) :: snapshot=initial_snapshot
        type(scope_range), allocatable :: scopes(:)
        type(local_object), allocatable :: locals(:)
        integer :: count=0
    contains
        procedure :: collect
    end type
contains
    subroutine collect(self,v,st,names,opening,sig)
        class(lifetime_cache), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:)
        class(declaration_lookup), intent(in) :: names
        integer, intent(in) :: opening
        type(procedure_interface), pointer, intent(in) :: sig
        type(scope_evidence) :: evidence
        type(attribute_info) :: a
        type(local_object) :: obj
        type(local_object), allocatable :: more(:)
        type(entity_ref) :: ref,def
        type(declaration_facts) :: facts
        type(array_info) :: bounds
        integer :: s,k,t,d,last
        logical :: uncertain,empty
        if (.not.self%snapshot%matches(v%snapshot).or..not.allocated(self%scopes)) then
            if (allocated(self%scopes)) deallocate(self%scopes)
            allocate(self%scopes(ubound(st,1)))
            self%snapshot=v%snapshot
            self%count=0
        end if
        associate(range=>self%scopes(opening))
            if (range%first/=0) return
            range%first=self%count+1
            call evidence%collect(v,st,names,opening)
            range%storage=evidence%storage_count()>0
            last=st(opening)%closing-1
            if (last<0) then
                range%incomplete=.true.
                last=size(v%stmt)-1
            end if
            do s=opening+1,last
                if (st(s)%scope/=opening.or..not.allocated(st(s)%decl)) cycle
                associate(decl=>st(s)%decl)
                    if (decl%is_parameter) cycle
                    do k=1,size(decl%entities)
                        a=evidence%describe(v,st,names,s,k)
                        if (a%first(attr_pointer)==0) then
                            if (decl%is_procedure.or.any(a%first([attr_external,attr_intrinsic])/=0)) cycle
                        end if
                        uncertain=a%incomplete.or.a%violates(814).or.a%violates(893).or.a%violates(862).or. &
                            a%violates(8122).or.a%violates(8123)
                        range%incomplete=range%incomplete.or.uncertain
                        if (a%saved.or.a%blank_common.or.a%result_name/=0) cycle
                        t=a%name
                        obj=local_object(token=t,possible=uncertain.or.a%common_name/=0,coarray=a%first(attr_codimension)/=0)
                        if (a%dummy/=0) then
                            if (.not.associated(sig)) cycle
                            if (.not.allocated(sig%names).or..not.allocated(sig%dummy)) cycle
                            d=findloc(sig%names,selector(v,v%lo(t),v%hi(t)),dim=1)
                            if (d==0) cycle
                            if (sig%dummy(d)%intent/=intent_out.or.sig%dummy(d)%declared%category/=derived) cycle
                            if (iand(sig%dummy(d)%attributes,ior(is_pointer,is_allocatable))/=0) cycle
                            obj%out_dummy=.true.
                            obj%possible=uncertain.or.iand(sig%dummy(d)%attributes,is_optional)/=0
                        end if
                        if (decl%is_procedure) then
                            obj%attributes=ior(is_pointer,is_procedure)
                        else
                            ref=names%find(v%text,v%lo,v%hi,v%hash,t,opening,.false.)
                            if (ref%statement/=s.or.ref%entity/=k.or.ref%callable) then
                                range%incomplete=.true.
                                cycle
                            end if
                            call resolved_facts(v,st,names,ref,facts,bounds)
                            obj%attributes=facts%attributes
                            if (iand(obj%attributes,is_constant)/=0) cycle
                            obj%category=facts%spec%category
                            obj%rank=facts%rank
                            if (iand(obj%attributes,ior(is_pointer,is_allocatable))==0) then
                                ! 19.6.2: these cannot become undefined at exit.
                                empty=obj%category==string_type.and.facts%spec%char_length==0
                                if (bounds%rank>0) empty=empty.or.any(bounds%extent(:bounds%rank)==0)
                                if (empty.and..not.a%automatic) cycle
                                obj%automatic_empty=empty
                            end if
                            if (obj%category==derived.and.facts%spec%type_name>0) then
                                def=names%find(v%text,v%lo,v%hi,v%hash,facts%spec%type_name,opening,.true.,derived=.true.)
                                obj%definition=def%statement
                            end if
                        end if
                        if (.not.allocated(self%locals)) allocate(self%locals(16))
                        if (self%count==size(self%locals)) then
                            allocate(more(2*self%count))
                            more(:self%count)=self%locals
                            call move_alloc(more,self%locals)
                        end if
                        self%count=self%count+1
                        self%locals(self%count)=obj
                    end do
                end associate
            end do
            range%last=self%count
        end associate
    end subroutine
end module
