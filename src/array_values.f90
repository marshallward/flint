! Selected-view array characteristics. No provider token survives a link.
module array_values
    use iso_fortran_env, only: int64
    use declarations, only: span, attr_rank,attr_value,spelling
    use semantic_views, only: semantic_source
    use syntax, only: statement
    use declared_types, only: entity_ref, declaration_lookup, declaration_facts, facts_for, &
        is_pointer,is_allocatable,is_dummy,is_assumed_rank,is_assumed_shape,whole,mark_optional_dummy,declared_shape
    use array_specs, only: dimension_spec,literal_bound,literal_extents
    use coarray_syntax, only: coshape_spec,read_coshape
    use expressions, only: expression_tree,read_expression,parse_complete,name_node,literal_node, &
        group_node,positive,negative,add,subtract,multiply,divide,array_node,type_spec_node
    implicit none
    private
    integer, parameter, public :: unknown_bound=-huge(0)
    integer, parameter :: limit=huge(0)/2-1
    type, public :: array_info
        integer :: rank=-1,corank=0,constraint=0
        integer :: lower(15)=unknown_bound,extent(15)=-1
        ! -1 unknown; scalar constants use value(1), vectors use :count.
        integer :: count=-1,value(15)=unknown_bound
    end type
    type, abstract, public :: bound_provider
    contains
        procedure(get_parameter), deferred :: bound_parameter
    end type
    abstract interface
        subroutine get_parameter(self,v,scope,t,result)
            import bound_provider,semantic_source,array_info
            class(bound_provider), intent(inout) :: self
            type(semantic_source), intent(in) :: v
            integer, intent(in) :: scope,t
            type(array_info), intent(out) :: result
        end subroutine
    end interface
    public :: resolved_facts, integer_expression
contains
    ! Only small integer operations required for bounds. Keep intermediate
    ! products wide and bound both recursion and total expansion of aliases.
    integer function integer_expression(v,items,names,scope,tokens,imports) result(value)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        class(declaration_lookup), intent(in) :: names
        integer, intent(in) :: scope
        type(span), intent(in) :: tokens
        class(bound_provider), optional, intent(inout) :: imports
        integer :: budget
        budget=128
        value=scalar(tokens,scope,0)
    contains
        recursive integer function scalar(s,owner,depth) result(x)
            type(span), intent(in) :: s
            integer, intent(in) :: owner,depth
            type(expression_tree) :: tree
            x=unknown_bound
            if (s%first==0.or.depth>24.or.budget<=0) return
            if (literal_bound(v,s,x)) return
            x=unknown_bound
            if (s%first==s%last) then
                if (v%hash(s%first)/=0) x=parameter(s%first,owner,depth+1)
                return
            end if
            call read_expression(v,s,tree)
            if (tree%status==parse_complete.and.tree%root>0) x=evaluate(tree,tree%root,owner,depth+1)
        end function

        recursive integer function parameter(t,owner,depth) result(x)
            integer, intent(in) :: t,owner,depth
            type(entity_ref) :: ref
            type(array_info) :: remote
            type(declaration_facts) :: info
            x=unknown_bound
            budget=budget-1
            if (budget<0.or.depth>24) return
            ref=names%find(v%text,v%lo,v%hi,v%hash,t,owner,.true.)
            if (present(imports).and.(ref%statement==0.or.ref%scope/=owner)) then
                call imports%bound_parameter(v,owner,t,remote)
                if (remote%count==0) x=remote%value(1)
                if (remote%count>=0.or.remote%rank>=0) return
            end if
            if (ref%constant_value%first==0.or.ref%entity<=0) return
            info=facts_for(v,items,ref,names)
            if (info%rank/=0.or.info%spec%category/=whole) return
            x=scalar(ref%constant_value,ref%scope,depth)
        end function

        recursive integer function evaluate(tree,j,owner,depth) result(x)
            type(expression_tree), intent(in) :: tree
            integer, intent(in) :: j,owner,depth
            integer :: a,b,l,r
            integer(int64) :: wide
            x=unknown_bound
            budget=budget-1
            if (depth>24.or.budget<0.or.j==0) return
            associate(node=>tree%nodes(j))
                a=node%child
                select case(node%kind)
                case(literal_node)
                    if (.not.literal_bound(v,span(node%first,node%last),x)) x=unknown_bound
                case(name_node)
                    x=parameter(node%token,owner,depth+1)
                case(group_node,positive,negative)
                    x=evaluate(tree,a,owner,depth+1)
                    if (node%kind==negative.and.x/=unknown_bound) x=-x
                case(add,subtract,multiply,divide)
                    b=tree%nodes(a)%next
                    l=evaluate(tree,a,owner,depth+1)
                    if (l==unknown_bound) return
                    r=evaluate(tree,b,owner,depth+1)
                    if (r==unknown_bound) return
                    wide=l
                    select case(node%kind)
                    case(add)
                        wide=wide+r
                    case(subtract)
                        wide=wide-r
                    case(multiply)
                        wide=wide*r
                    case(divide)
                        if (r==0) return
                        wide=wide/r
                    end select
                    if (abs(wide)<=limit) x=int(wide)
                end select
            end associate
        end function
    end function

    ! Keep the axis spans on the stack. Every typed consumer gets the
    ! same refinement of the structural declaration, including RANK(0).
    subroutine resolved_facts(v,items,names,ref,info,result,imports)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        class(declaration_lookup), intent(in) :: names
        type(entity_ref), intent(in) :: ref
        type(declaration_facts), intent(out) :: info
        type(array_info), intent(out) :: result
        class(bound_provider), optional, intent(inout) :: imports
        type(dimension_spec) :: axes(15)
        info=facts_for(v,items,ref,names,axes)
        result%rank=info%rank
        if (ref%entity<=0) return
        if (info%shape%first==0.and.ref%constant_value%first==0.and.ref%separate_coshape%first==0) then
            associate(d=>items(ref%statement)%decl)
                if (info%rank==0.and..not.d%has(attr_rank)) then
                    associate(co=>d%coshape(ref%entity))
                        if (co%first==0) return
                    end associate
                end if
            end associate
        end if
        call resolve_array(v,items,names,ref,info,axes,result,imports)
        info%rank=result%rank
        if (result%rank==0) info%attributes=iand(info%attributes,not(is_assumed_shape))
        if (info%shape%first==0.and.result%rank>0.and.iand(info%attributes,ior(is_pointer,is_allocatable))==0) &
            info%attributes=ior(info%attributes,is_assumed_shape)
    end subroutine

    subroutine resolve_array(v,items,names,ref,info,axes,result,imports)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        class(declaration_lookup), intent(in) :: names
        type(entity_ref), intent(in) :: ref
        type(declaration_facts), intent(in) :: info
        type(array_info), intent(out) :: result
        class(bound_provider), optional, intent(inout) :: imports
        type(entity_ref) :: dummy
        type(coshape_spec) :: co
        type(span) :: coshape
        type(dimension_spec), intent(in) :: axes(15)
        integer :: i,n,x,lo(15),hi(15),nl,nu
        result%rank=info%rank
        if (ref%entity<=0) return
        associate(d=>items(ref%statement)%decl)
            coshape=d%coshape(ref%entity)
            if (coshape%first==0) coshape=ref%separate_coshape
            if (coshape%first/=0) then
                call read_coshape(v,coshape,co)
                result%corank=merge(co%corank,-1,co%complete)
                if (co%complete) then
                    if (iand(info%attributes,is_allocatable)/=0) then
                        if (.not.co%deferred) result%constraint=827
                    else if (co%deferred) then
                        result%constraint=828
                    end if
                end if
            end if
            if (iand(info%attributes,is_assumed_rank)/=0) then
                dummy=ref
                call mark_optional_dummy(v,items,dummy)
                if (iand(dummy%attributes,is_dummy)==0.or.result%corank>0.or.d%has(attr_value)) result%constraint=839
            end if
            do i=1,size(d%attributes)
                associate(a=>d%attributes(i))
                    if (a%kind/=attr_rank) cycle
                    if (a%last<a%first+3) return
                    x=integer_expression(v,items,names,ref%scope,span(a%first+2,a%last-1),imports)
                    if (x/=unknown_bound) then
                        if (x<0.or.x>15) then
                            result%constraint=863
                            return
                        end if
                        result%rank=x
                    end if
                    if (iand(info%attributes,ior(is_pointer,is_allocatable))==0) then
                        dummy=ref
                        call mark_optional_dummy(v,items,dummy)
                        if (iand(dummy%attributes,is_dummy)==0) result%constraint=864
                        if (result%rank>0) result%lower(:result%rank)=1
                    end if
                end associate
            end do
        end associate
        if (ref%constant_value%first/=0.and.info%spec%category==whole) then
            if (info%rank==0) then
                result%count=0
                result%value(1)=integer_expression(v,items,names,ref%scope,ref%constant_value,imports)
            else if (info%rank==1.and.is_constructor(ref%constant_value)) then
                call constructor(ref%constant_value,ref%scope,result%value,result%count)
            end if
        end if
        if (info%shape%first/=0) then
            n=info%rank
            if (axes(2)%rule==0.and.(axes(1)%rule==815.or.(axes(1)%rule==820.and.axes(1)%lower%first/=0))) then
                call bound(axes(1)%lower,lo,nl)
                if (axes(1)%lower%first==0) lo=1
                call bound(axes(1)%upper,hi,nu)
                if (nl>=0.and.nu>=0.and.nl/=nu) then
                    result%constraint=832
                    result%rank=-1
                    return
                end if
                if (max(nl,nu)>=0) result%rank=max(nl,nu)
                if (result%rank>0.and.result%rank<=15) then
                    result%lower(:result%rank)=lo(:result%rank)
                    do i=1,result%rank
                        if (lo(i)/=unknown_bound.and.hi(i)/=unknown_bound) result%extent(i)=max(0,hi(i)-lo(i)+1)
                    end do
                end if
            else if (n>0.and.n<=15) then
                do i=1,n
                    x=1
                    if (axes(i)%lower%first/=0) x=integer_expression(v,items,names,ref%scope,axes(i)%lower,imports)
                    if (axes(i)%upper%first==0.and.iand(info%attributes,ior(is_allocatable,is_pointer))/=0) cycle
                    result%lower(i)=x
                    if (x==unknown_bound.or.axes(i)%upper%first==0) cycle
                    x=integer_expression(v,items,names,ref%scope,axes(i)%upper,imports)
                    if (x/=unknown_bound) result%extent(i)=max(0,x-result%lower(i)+1)
                end do
                if (n==1.and.axes(1)%star/=0.and.result%count>=0) result%extent(1)=result%count
            end if
        end if
        if (result%rank>=0.and.result%corank>=0.and.result%rank+result%corank>15) result%constraint=822
    contains
        logical function is_constructor(tokens)
            type(span), intent(in) :: tokens
            is_constructor=.false.
            if (tokens%first==0.or.tokens%last<=tokens%first+1) return
            select case(spelling(v%text,v%lo,v%hi,tokens%first))
            case('[','(/')
                is_constructor=.true.
            end select
        end function

        subroutine constructor(tokens,owner,values,count)
            type(span), intent(in) :: tokens
            integer, intent(in) :: owner
            integer, intent(out) :: values(15),count
            type(expression_tree) :: tree
            integer :: j,k
            values=unknown_bound
            count=-1
            call read_expression(v,tokens,tree)
            if (tree%status/=parse_complete.or.tree%root==0) return
            if (tree%nodes(tree%root)%kind/=array_node) return
            j=tree%nodes(tree%root)%child
            k=0
            do while(j/=0)
                associate(node=>tree%nodes(j))
                    if (node%kind/=type_spec_node) then
                        if (k==15) return
                        k=k+1
                        values(k)=integer_expression(v,items,names,owner,span(node%first,node%last),imports)
                        if (values(k)==unknown_bound) return
                    end if
                    j=node%next
                end associate
            end do
            count=k
        end subroutine

        subroutine bound(tokens,values,count)
            type(span), intent(in) :: tokens
            integer, intent(out) :: values(15),count
            type(entity_ref) :: src
            type(array_info) :: remote
            type(span) :: dims
            integer :: t,k,extent(1)
            count=-1
            values=unknown_bound
            t=tokens%first
            if (t==0) return
            if (t==tokens%last.and.v%hash(t)/=0) then
                src=names%find(v%text,v%lo,v%hi,v%hash,t,ref%scope,.true.)
                if (present(imports).and.(src%statement==0.or.src%scope/=ref%scope)) then
                    call imports%bound_parameter(v,ref%scope,t,remote)
                    if (remote%rank==1) then
                        count=remote%extent(1)
                        if (remote%count==count.and.count>=0) values=remote%value
                        return
                    else if (remote%rank==0) then
                        values=remote%value(1)
                        return
                    end if
                end if
                if (is_constructor(src%constant_value)) then
                    call constructor(src%constant_value,src%scope,values,count)
                    if (count>=0) return
                end if
                dims=declared_shape(items,src)
                if (dims%first/=0) then
                    call literal_extents(v,dims,extent)
                    count=extent(1)
                    values=unknown_bound
                    return
                end if
            else if (is_constructor(tokens)) then
                call constructor(tokens,ref%scope,values,count)
                if (count>=0) return
            end if
            k=integer_expression(v,items,names,ref%scope,tokens,imports)
            values=k
        end subroutine
    end subroutine
end module
