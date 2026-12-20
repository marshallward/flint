! Entity roles depend on the declaring scope as well as the declaration.
module symbols
    use bulk_scanner, only: folded_code
    use declarations, only: span, spelling, group_end
    use syntax, only: statement
    implicit none
    private
    public :: entity_role, object_role, parameter_role, component_role, dummy_role, procedure_role
    public :: argument_lists
    public :: local_names, visible_name
    integer, parameter :: object_role=1, parameter_role=2, component_role=3, dummy_role=4, procedure_role=5

    ! Heads are indexed by lexical scope, links by declaring statement.
    ! Keep type definitions separate from objects such as type(t) :: t.
    type local_names
        private
        integer, allocatable :: declarations(:), types(:), next(:)
    contains
        procedure :: build
        procedure :: find
    end type
contains
    pure logical function same_name(text,lo,hi,hash,a,b) result(equal)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),a,b
        integer :: k
        equal=.false.
        if (hash(a)/=hash(b).or.hi(a)-lo(a)/=hi(b)-lo(b)) return
        do k=1,hi(a)-lo(a)
            if (folded_code(text(lo(a)+k))/=folded_code(text(lo(b)+k))) return
        end do
        equal=.true.
    end function

    ! Physical spacing streams declarations in source order. Search the
    ! visible prefix backwards, preserving the sign denoting a procedure.
    integer function visible_name(text,lo,hi,hash,names,t) result(name)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),names(:),t
        integer :: j
        do j=size(names),1,-1
            name=names(j)
            if (hash(abs(name))/=hash(t)) cycle
            if (same_name(text,lo,hi,hash,abs(name),t)) return
        end do
        name=0
    end function

    subroutine build(self,items)
        class(local_names), intent(out) :: self
        type(statement), intent(in) :: items(0:)
        integer :: s,p,n
        n=ubound(items,1)
        allocate(self%declarations(0:n),self%types(0:n),self%next(n))
        self%declarations=0
        self%types=0
        do s=1,n
            p=items(s)%scope
            if (allocated(items(s)%decl%entities)) then
                self%next(s)=self%declarations(p)
                self%declarations(p)=s
            else if (items(s)%kind=='type'.and.items(s)%name>0) then
                self%next(s)=self%types(p)
                self%types(p)=s
            end if
        end do
    end subroutine

    ! Return the declaring statement, or zero. Component lookup must
    ! stay in its type; ordinary names may continue into host scopes.
    integer function find(self,text,lo,hi,hash,items,t,owner,host,derived) result(s)
        class(local_names), intent(in) :: self
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),t,owner
        type(statement), intent(in) :: items(0:)
        logical, intent(in) :: host
        logical, optional, intent(in) :: derived
        integer :: p,j
        logical :: types
        types=.false.
        if (present(derived)) types=derived
        p=owner
        do
            s=merge(self%types(p),self%declarations(p),types)
            do while(s/=0)
                if (types) then
                    if (same_name(text,lo,hi,hash,t,items(s)%name)) return
                else
                    do j=1,size(items(s)%decl%entities)
                        if (same_name(text,lo,hi,hash,t,items(s)%decl%entities(j)%tokens%first)) return
                    end do
                end if
                s=self%next(s)
            end do
            if (.not.host.or.p==0) return
            p=items(p)%scope
        end do
    end function

    ! Index by scope, including slot zero and headerless main programs.
    subroutine argument_lists(text,lo,hi,stmt,items,args)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),stmt(:)
        type(statement), intent(in) :: items(0:)
        type(span), allocatable, intent(out) :: args(:)
        integer :: s,name,finish
        allocate(args(0:ubound(items,1)))
        do s=1,size(stmt)-1
            if (items(s)%kind/='function'.and.items(s)%kind/='subroutine') cycle
            name=items(s)%name
            if (name==0.or.name>=stmt(s+1)) cycle
            if (spelling(text,lo,hi,name+1)/='(') cycle
            finish=group_end(text,lo,hi,name+1,stmt(s+1))
            if (finish>name+2) args(s)=span(name+2,finish-1)
        end do
    end subroutine

    ! A procedure can itself be a dummy or a component. Its callability
    ! remains available independently through decl%is_procedure.
    integer function entity_role(text,lo,hi,hash,items,args,s,j) result(role)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),s,j
        type(statement), intent(in) :: items(0:)
        type(span), intent(in) :: args(0:)
        integer :: name,a
        associate(owner=>items(items(s)%scope), decl=>items(s)%decl, list=>args(items(s)%scope))
            if (owner%kind=='type') then
                role=component_role
            else if (decl%is_parameter) then
                role=parameter_role
            else
                role=merge(procedure_role,object_role,decl%is_procedure)
                if (list%first==0) return
                name=decl%entities(j)%tokens%first
                do a=list%first,list%last
                    if (.not.same_name(text,lo,hi,hash,a,name)) cycle
                    role=dummy_role
                    return
                end do
            end if
        end associate
    end function
end module
