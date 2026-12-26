! Selected-view array characteristics. No provider token survives a link.
module array_values
    use iso_fortran_env, only: int64
    use intrinsic_catalog, only: intrinsic_id,procedures
    use flint_statements, only: stmt_function,stmt_subroutine
    use bulk_scanner, only: fold_span
    use declarations, only: span, attr_rank,attr_value,spelling
    use semantic_views, only: semantic_source
    use syntax, only: statement
    use declared_types, only: entity_ref, declaration_lookup, declaration_facts, facts_for, &
        is_pointer,is_allocatable,is_dummy,is_assumed_rank,is_assumed_shape,whole,mark_optional_dummy,declared_shape,same_name
    use expressions, only: implied_do_node,control_node,triplet_node
    use array_specs, only: dimension_spec,literal_bound,literal_extents,sequence_size
    use coarray_syntax, only: coshape_spec,read_coshape
    use expressions, only: expression_tree,read_expression,parse_complete,name_node,literal_node, &
        group_node,positive,negative,add,subtract,multiply,divide,power,array_node,type_spec_node,reference_node,keyword_node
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
    ! Only unresolved module expressions need owned storage. In postfix
    ! order operands precede their operator; no selected-view tokens remain.
    type, public :: bound_term
        integer :: op=0,value=0
        character(63) :: name=''
    end type
    ! Axis zero is the scalar initializer, -i and i are lower and
    ! upper bounds, and 15+i is element i of a vector initializer.
    type pending_bound
        integer :: axis=0
        type(bound_term), allocatable :: terms(:)
    end type
    type, public :: pending_bounds
        logical :: single=.false.
        type(pending_bound), allocatable :: list(:)
    end type
    type, abstract, public :: bound_provider
    contains
        procedure(get_parameter), deferred :: bound_parameter
        procedure(visible_function), deferred :: allows_intrinsic
        procedure(spec_value), deferred :: specification_value
    end type
    abstract interface
        integer function spec_value(self,v,scope,t,values)
            import bound_provider,semantic_source
            class(bound_provider), intent(inout) :: self
            type(semantic_source), intent(in) :: v
            integer, intent(in) :: scope,t,values(:)
        end function
        logical function visible_function(self,v,scope,name)
            import bound_provider,semantic_source
            class(bound_provider), intent(inout) :: self
            type(semantic_source), intent(in) :: v
            integer, intent(in) :: scope
            character(*), intent(in) :: name
        end function
        subroutine get_parameter(self,v,scope,t,result)
            import bound_provider,semantic_source,array_info
            class(bound_provider), intent(inout) :: self
            type(semantic_source), intent(in) :: v
            integer, intent(in) :: scope,t
            type(array_info), intent(out) :: result
        end subroutine
    end interface
    public :: resolved_facts, integer_operation,integer_intrinsic,array_inquiry,integer_terms,constant_vector
contains
    ! DIM=0 here denotes an omitted argument. Empty axes have inquiry
    ! bounds 1:0 irrespective of their written bounds (16.9.119, 16.9.215).
    integer function array_inquiry(name,rank,lower,extent,axis) result(x)
        character(*), intent(in) :: name
        integer, intent(in) :: rank,lower(:),extent(:),axis
        x=unknown_bound
        if (rank<1.or.rank>size(extent).or.axis<0.or.axis>rank) return
        if (axis==0) then
            if (name/='size') return
            x=sequence_size(rank,extent,lower)
            if (x<0.or.x>limit) x=unknown_bound
            return
        end if
        if (extent(axis)<0) return
        select case(name)
        case('size')
            x=extent(axis)
        case('lbound')
            x=merge(1,lower(axis),extent(axis)==0)
        case('ubound')
            if (extent(axis)==0) then
                x=0
            else if (lower(axis)/=unknown_bound) then
                x=lower(axis)+extent(axis)-1
            end if
        end select
        if (abs(x)>limit) x=unknown_bound
    end function

    ! The same checked arithmetic applies to local bounds, linked summaries
    ! and postorder expression facts. Never evaluate a host-sized power first.
    pure integer function integer_operation(op,l,r) result(x)
        integer, intent(in) :: op,l,r
        integer(int64) :: wide,factor
        integer :: exponent
        x=unknown_bound
        if (l==unknown_bound.or.r==unknown_bound) return
        wide=l
        select case(op)
        case(add)
            wide=wide+r
        case(subtract)
            wide=wide-r
        case(multiply)
            wide=wide*r
        case(divide)
            if (r==0) return
            wide=wide/r
        case(power)
            if (l==0.and.r<=0) return
            if (r<0.and.abs(l)>1) then
                x=0
                return
            end if
            exponent=abs(r)
            factor=l
            wide=1
            do while(exponent>0)
                if (btest(exponent,0)) wide=wide*factor
                if (abs(wide)>limit) return
                exponent=exponent/2
                if (exponent==0) exit
                factor=factor*factor
                if (abs(factor)>limit) return
            end do
        case default
            return
        end select
        if (abs(wide)<=limit) x=int(wide)
    end function

    pure integer function integer_intrinsic(id,values) result(x)
        integer, intent(in) :: id,values(:)
        integer :: n
        x=unknown_bound
        n=size(values)
        if (id<=0.or.n<1.or.any(values==unknown_bound)) return
        select case(procedures(id)%name)
        case('abs')
            if (n==1) x=abs(values(1))
        case('max')
            if (n>=2) x=maxval(values)
        case('min')
            if (n>=2) x=minval(values)
        case('mod','modulo','sign','dim')
            if (n/=2) return
            associate(a=>values(1),b=>values(2))
                select case(procedures(id)%name)
                case('mod')
                    if (b/=0) x=mod(a,b)
                case('modulo')
                    if (b/=0) x=modulo(a,b)
                case('sign')
                    x=sign(a,b)
                case('dim')
                    x=dim(a,b)
                    if (x>limit) x=unknown_bound
                end select
            end associate
        end select
    end function

    ! Only small integer operations required for bounds. Keep intermediate
    ! products wide and bound both recursion and total expansion of aliases.
    subroutine constant_vector(v,items,names,scope,tree,root,out,imports)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        class(declaration_lookup), intent(in) :: names
        integer, intent(in) :: scope,root
        type(expression_tree), intent(in) :: tree
        type(array_info), intent(out) :: out
        class(bound_provider), optional, intent(inout) :: imports
        integer :: budget,scalar
        budget=512
        scalar=integer_expression(v,items,names,scope,span(tree%nodes(root)%first,tree%nodes(root)%last), &
                                  imports,budget,out,source=tree,root=root)
    end subroutine

    recursive integer function integer_expression(v,items,names,scope,tokens,imports,budget,vector,specification, &
                                                  source,root) result(value)
        type(expression_tree), optional, intent(in) :: source
        integer, optional, intent(in) :: root
        logical, optional, intent(in) :: specification
        type(array_info), optional, intent(out) :: vector
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        class(declaration_lookup), intent(in) :: names
        integer, intent(in) :: scope
        type(span), intent(in) :: tokens
        class(bound_provider), optional, intent(inout) :: imports
        integer, intent(inout) :: budget
        integer :: active,hidden,indices(8),iteration(8)
        logical :: allow_function
        type(expression_tree) :: parsed
        active=0
        hidden=0
        allow_function=.false.
        if (present(specification)) allow_function=specification
        value=unknown_bound
        if (tokens%first==0.or.budget<=0) return
        if (present(vector)) then
            if (present(source).and.present(root)) then
                call elements(source,root,scope,0,vector)
            else
                call read_expression(v,tokens,parsed)
                if (parsed%status/=parse_complete.or.parsed%root==0) return
                call elements(parsed,parsed%root,scope,0,vector)
            end if
            if (vector%rank==0) value=vector%value(1)
        else
            value=scalar(tokens,scope,0)
        end if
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
            integer :: saved
            logical :: caller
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
            ! A named constant's initializer has its own lexical scope.
            ! Neither an implied DO index nor permission to reference a
            ! specification function crosses this boundary.
            saved=hidden
            caller=allow_function
            hidden=active
            allow_function=.false.
            x=scalar(ref%constant_value,ref%scope,depth)
            hidden=saved
            allow_function=caller
        end function

        recursive integer function inquiry(tree,j,id,owner,depth) result(x)
            type(expression_tree), intent(in) :: tree
            integer, intent(in) :: j,id,owner,depth
            type(entity_ref) :: ref
            type(declaration_facts) :: decl
            type(dimension_spec) :: axes(15)
            type(array_info) :: a
            integer :: t,k,axis
            x=unknown_bound
            if (j==0.or.depth>24.or.budget<=0) return
            axis=0
            k=tree%nodes(j)%next
            if (k/=0) then
                if (tree%nodes(k)%next/=0) return
                if (tree%nodes(k)%kind==keyword_node) then
                    if (spelling(v%text,v%lo,v%hi,tree%nodes(k)%token)/='dim') return
                    k=tree%nodes(k)%child
                end if
                axis=evaluate(tree,k,owner,depth+1)
                if (axis<1.or.axis>15) return
            end if
            if (tree%nodes(j)%kind/=name_node) then
                call elements(tree,j,owner,depth+1,a)
                if (a%rank/=1.or.a%count<0) return
                x=array_inquiry(procedures(id)%name,1,[1],[a%count],axis)
                return
            end if
            t=tree%nodes(j)%token
            ref=names%find(v%text,v%lo,v%hi,v%hash,t,owner,.true.)
            if (present(imports).and.(ref%statement==0.or.ref%scope/=owner)) then
                call imports%bound_parameter(v,owner,t,a)
                if (a%rank>=0) then
                    x=array_inquiry(procedures(id)%name,a%rank,a%lower,a%extent,axis)
                    return
                end if
            end if
            if (ref%entity<=0) return
            decl=facts_for(v,items,ref,names,axes)
            if (decl%rank<=0.or.decl%rank>15.or.decl%shape%first==0) return
            a%rank=decl%rank
            ! Re-enter the same bound rules, charging for the declaration
            ! as well as its expression nodes to bound cyclic inquiries.
            budget=budget-8
            if (budget<=0) return
            call resolve_array(v,items,names,ref,decl,axes,a,budget,imports)
            x=array_inquiry(procedures(id)%name,a%rank,a%lower,a%extent,axis)
        end function

        integer function intrinsic_at(t,owner) result(id)
            integer, intent(in) :: t,owner
            id=intrinsic_id(spelling(v%text,v%lo,v%hi,t))
            if (id==0) return
            if (.not.names%allows_intrinsic(v,items,t,owner,present(imports))) id=0
            if (present(imports).and.id/=0) then
                if (.not.imports%allows_intrinsic(v,owner,trim(procedures(id)%name))) id=0
            end if
        end function

        ! Only named integer constants can supply element values. Resolve
        ! their initializers outside any enclosing constructor's index scope.
        recursive subroutine named_vector(t,owner,a)
            integer, intent(in) :: t,owner
            type(array_info), intent(out) :: a
            type(entity_ref) :: ref
            type(declaration_facts) :: decl
            type(dimension_spec) :: axes(15)
            if (budget<=8) return
            ref=names%find(v%text,v%lo,v%hi,v%hash,t,owner,.true.)
            if (present(imports).and.(ref%statement==0.or.ref%scope/=owner)) then
                call imports%bound_parameter(v,owner,t,a)
                if (a%rank>=0) return
            end if
            if (ref%entity<=0.or.ref%constant_value%first==0) return
            decl=facts_for(v,items,ref,names,axes)
            if (decl%rank/=1.or.decl%spec%category/=whole) return
            budget=budget-8
            call resolve_array(v,items,names,ref,decl,axes,a,budget,imports)
            if (a%count/=a%extent(1)) a%count=-1
        end subroutine

        recursive subroutine elements(tree,j,owner,depth,out)
            type(expression_tree), intent(in) :: tree
            integer, intent(in) :: j,owner,depth
            type(array_info), intent(out) :: out
            type(array_info) :: left,right
            integer :: a,b,k,n,i,t,ctrl,limits(3),step,first,last,x,id
            budget=budget-1
            if (j==0.or.depth>24.or.budget<=0) return
            associate(node=>tree%nodes(j))
                a=node%child
                select case(node%kind)
                case(array_node,implied_do_node)
                    ctrl=0
                    limits=1
                    if (node%kind==implied_do_node) then
                        if (active==size(indices)) return
                        ctrl=a
                        do while(tree%nodes(ctrl)%next/=0)
                            ctrl=tree%nodes(ctrl)%next
                        end do
                        if (tree%nodes(ctrl)%kind/=control_node) return
                        b=tree%nodes(ctrl)%child
                        if (tree%nodes(b)%kind==type_spec_node) b=tree%nodes(b)%next
                        do i=1,3
                            if (b==0) exit
                            limits(i)=evaluate(tree,b,owner,depth+1)
                            if (limits(i)==unknown_bound) return
                            b=tree%nodes(b)%next
                        end do
                        if (limits(3)==0) return
                        active=active+1
                        indices(active)=tree%nodes(ctrl)%token
                    end if
                    n=0
                    outer: do i=limits(1),limits(2),limits(3)
                        if (ctrl/=0) iteration(active)=i
                        b=a
                        do while(b/=ctrl)
                            if (tree%nodes(b)%kind==type_spec_node) then
                                if (spelling(v%text,v%lo,v%hi,tree%nodes(b)%first)/='integer') then
                                    n=-1
                                    exit outer
                                end if
                            else
                                call elements(tree,b,owner,depth+1,left)
                                k=merge(1,left%count,left%rank==0)
                                if (left%count<0.or.n+k>size(out%value)) then
                                    n=-1
                                    exit outer
                                end if
                                out%value(n+1:n+k)=left%value(:k)
                                n=n+k
                            end if
                            b=tree%nodes(b)%next
                        end do
                    end do outer
                    if (ctrl/=0) active=active-1
                    if (n<0) return
                    out%rank=1
                    out%count=n
                case(group_node,positive,negative)
                    call elements(tree,a,owner,depth+1,out)
                    if (node%kind==negative.and.out%count>=0) then
                        k=max(1,out%count)
                        where(out%value(:k)/=unknown_bound) out%value(:k)=-out%value(:k)
                    end if
                case(add,subtract,multiply,divide,power)
                    b=tree%nodes(a)%next
                    call elements(tree,a,owner,depth+1,left)
                    if (left%count<0) return
                    call elements(tree,b,owner,depth+1,right)
                    if (right%count<0) return
                    if (left%rank==1.and.right%rank==1.and.left%count/=right%count) return
                    out%rank=max(left%rank,right%rank)
                    out%count=max(left%count,right%count)
                    do i=1,merge(1,out%count,out%rank==0)
                        x=integer_operation(node%kind,left%value(merge(i,1,left%rank==1)),right%value(merge(i,1,right%rank==1)))
                        if (x==unknown_bound) then
                            out%count=-1
                            return
                        end if
                        out%value(i)=x
                    end do
                case default
                    if (node%kind==name_node) then
                        t=node%token
                        do i=active,hidden+1,-1
                            if (same_name(v%text,v%lo,v%hi,v%hash,t,indices(i))) exit
                        end do
                        if (i==hidden) then
                            call named_vector(t,owner,left)
                            if (left%rank==1) then
                                out=left
                                return
                            end if
                        end if
                    else if (node%kind==reference_node) then
                        b=tree%nodes(a)%next
                        if (b/=0.and.tree%nodes(a)%kind==name_node) then
                            id=intrinsic_at(tree%nodes(a)%token,owner)
                            if (id/=0) then
                                select case(procedures(id)%name)
                                case('abs','min','max','sign','dim','mod','modulo')
                                    call elemental_values(tree,b,owner,depth+1,id,out)
                                    return
                                end select
                            end if
                            if (tree%nodes(b)%kind==triplet_node.and.tree%nodes(b)%next==0) then
                                call named_vector(tree%nodes(a)%token,owner,left)
                                if (left%rank/=1.or.left%count<0.or.left%lower(1)==unknown_bound) return
                                first=left%lower(1)
                                last=first+left%count-1
                                limits=[first,last,1]
                                k=tree%nodes(b)%child
                                do while(k/=0)
                                    i=tree%nodes(k)%slot
                                    if (i<1.or.i>3) return
                                    limits(i)=evaluate(tree,k,owner,depth+1)
                                    k=tree%nodes(k)%next
                                end do
                                step=limits(3)
                                if (any(limits==unknown_bound).or.step==0) return
                                n=0
                                do i=limits(1),limits(2),step
                                    if (i<first.or.i>last) return
                                    n=n+1
                                    out%value(n)=left%value(i-first+1)
                                end do
                                out%rank=1
                                out%count=n
                                return
                            end if
                        end if
                    end if
                    x=evaluate(tree,j,owner,depth+1)
                    if (x==unknown_bound) return
                    out%rank=0
                    out%count=0
                    out%value(1)=x
                end select
            end associate
        end subroutine

        recursive subroutine elemental_values(tree,first,owner,depth,id,out)
            type(expression_tree), intent(in) :: tree
            integer, intent(in) :: first,owner,depth,id
            type(array_info), intent(out) :: out
            type(array_info) :: arg
            integer :: j,n,i,m,values(16,15)
            if (depth>24) return
            n=0
            m=-1
            j=first
            do while(j/=0)
                if (n==size(values,1)) return
                call elements(tree,j,owner,depth+1,arg)
                if (arg%count<0) return
                n=n+1
                if (arg%rank==1) then
                    if (m>=0.and.m/=arg%count) return
                    m=arg%count
                    values(n,:m)=arg%value(:m)
                else
                    values(n,:)=arg%value(1)
                end if
                j=tree%nodes(j)%next
            end do
            do i=1,merge(1,m,m<0)
                out%value(i)=integer_intrinsic(id,values(:n,i))
                if (out%value(i)==unknown_bound) return
            end do
            out%rank=merge(1,0,m>=0)
            out%count=max(0,m)
        end subroutine

        recursive integer function evaluate(tree,j,owner,depth) result(x)
            type(expression_tree), intent(in) :: tree
            integer, intent(in) :: j,owner,depth
            integer :: a,b,l,r,t,id,n,values(16)
            type(array_info) :: vector_arg
            x=unknown_bound
            budget=budget-1
            if (depth>24.or.budget<0.or.j==0) return
            associate(node=>tree%nodes(j))
                a=node%child
                select case(node%kind)
                case(literal_node)
                    if (.not.literal_bound(v,span(node%first,node%last),x)) x=unknown_bound
                case(name_node)
                    do n=active,hidden+1,-1
                        if (.not.same_name(v%text,v%lo,v%hi,v%hash,node%token,indices(n))) cycle
                        x=iteration(n)
                        return
                    end do
                    x=parameter(node%token,owner,depth+1)
                case(group_node,positive,negative)
                    x=evaluate(tree,a,owner,depth+1)
                    if (node%kind==negative.and.x/=unknown_bound) x=-x
                case(reference_node)
                    if (tree%nodes(a)%kind/=name_node) return
                    t=tree%nodes(a)%token
                    b=tree%nodes(a)%next
                    if (b/=0) then
                        call named_vector(t,owner,vector_arg)
                        if (vector_arg%rank==1) then
                            if (vector_arg%count<1.or.tree%nodes(b)%next/=0.or.vector_arg%lower(1)==unknown_bound) return
                            l=evaluate(tree,b,owner,depth+1)
                            if (l==unknown_bound) return
                            n=l-vector_arg%lower(1)+1
                            if (n>=1.and.n<=vector_arg%count) x=vector_arg%value(n)
                            return
                        end if
                    end if
                    id=intrinsic_at(t,owner)
                    n=0
                    b=tree%nodes(a)%next
                    if (id==0) then
                        if (.not.allow_function) return
                        do while(b/=0)
                            if (n==size(values)) return
                            n=n+1
                            values(n)=evaluate(tree,b,owner,depth+1)
                            if (values(n)==unknown_bound) return
                            b=tree%nodes(b)%next
                        end do
                        if (present(imports)) then
                            x=imports%specification_value(v,owner,t,values(:n))
                        else
                            x=names%specification_value(v,items,owner,t,values(:n))
                        end if
                        return
                    end if
                    select case(procedures(id)%name)
                    case('sum','product','minval','maxval')
                        if (b==0) return
                        if (tree%nodes(b)%next/=0) return
                        call elements(tree,b,owner,depth+1,vector_arg)
                        n=vector_arg%count
                        if (vector_arg%rank/=1.or.n<0) return
                        select case(procedures(id)%name)
                        case('sum','product')
                            l=merge(add,multiply,procedures(id)%name=='sum')
                            x=merge(0,1,l==add)
                            do r=1,n
                                x=integer_operation(l,x,vector_arg%value(r))
                            end do
                        case('minval')
                            if (n>0) x=minval(vector_arg%value(:n))
                        case('maxval')
                            if (n>0) x=maxval(vector_arg%value(:n))
                        end select
                        return
                    case('size','lbound','ubound')
                        x=inquiry(tree,b,id,owner,depth+1)
                        return
                    end select
                    do while(b/=0)
                        if (n==size(values)) return
                        n=n+1
                        values(n)=evaluate(tree,b,owner,depth+1)
                        if (values(n)==unknown_bound) return
                        b=tree%nodes(b)%next
                    end do
                    x=integer_intrinsic(id,values(:n))
                case(add,subtract,multiply,divide,power)
                    b=tree%nodes(a)%next
                    l=evaluate(tree,a,owner,depth+1)
                    if (l==unknown_bound) return
                    r=evaluate(tree,b,owner,depth+1)
                    x=integer_operation(node%kind,l,r)
                end select
            end associate
        end function
    end function

    ! Keep the axis spans on the stack. Every typed consumer gets the
    ! same refinement of the structural declaration, including RANK(0).
    subroutine resolved_facts(v,items,names,ref,info,result,imports,pending)
        type(pending_bounds), allocatable, optional, intent(out) :: pending
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        class(declaration_lookup), intent(in) :: names
        type(entity_ref), intent(in) :: ref
        type(declaration_facts), intent(out) :: info
        type(array_info), intent(out) :: result
        class(bound_provider), optional, intent(inout) :: imports
        type(dimension_spec) :: axes(15)
        integer :: budget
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
        budget=512
        call resolve_array(v,items,names,ref,info,axes,result,budget,imports)
        if (present(pending)) call capture_bounds(v,ref,info,axes,result,pending)
        info%rank=result%rank
        if (result%rank==0) info%attributes=iand(info%attributes,not(is_assumed_shape))
        if (info%shape%first==0.and.result%rank>0.and.iand(info%attributes,ior(is_pointer,is_allocatable))==0) &
            info%attributes=ior(info%attributes,is_assumed_shape)
    end subroutine

    subroutine capture_bounds(v,ref,info,axes,result,pending)
        type(semantic_source), intent(in) :: v
        type(entity_ref), intent(in) :: ref
        type(declaration_facts), intent(in) :: info
        type(dimension_spec), intent(in) :: axes(15)
        type(array_info), intent(in) :: result
        type(pending_bounds), allocatable, intent(out) :: pending
        type(pending_bound) :: work(46)
        type(expression_tree) :: tree
        integer :: i,j,n
        logical :: ok
        n=0
        if (ref%constant_value%first/=0.and.info%spec%category==whole) then
            if (info%rank==0.and.result%value(1)==unknown_bound) then
                call save(ref%constant_value,0)
            else if (info%rank==1.and.result%count<0) then
                call read_expression(v,ref%constant_value,tree)
                if (tree%status==parse_complete.and.tree%root/=0) then
                    if (tree%nodes(tree%root)%kind==array_node) then
                        j=tree%nodes(tree%root)%child
                        do while(j/=0)
                            if (tree%nodes(j)%kind/=type_spec_node) then
                                if (n==15) exit
                                call store(j,16+n)
                                if (.not.ok) then
                                    n=0
                                    exit
                                end if
                            end if
                            j=tree%nodes(j)%next
                        end do
                    end if
                end if
            end if
        end if
        if (info%shape%first/=0.and.result%constraint==0) then
            do i=1,15
                if (axes(i)%rule==0) exit
                if (result%extent(i)>=0.or.axes(i)%upper%first==0) cycle
                if (result%lower(i)==unknown_bound) call save(axes(i)%lower,-i)
                call save(axes(i)%upper,i)
            end do
        end if
        if (n==0) return
        allocate(pending)
        pending%single=axes(1)%rule==815.and.axes(2)%rule==0
        allocate(pending%list(n))
        do i=1,n
            pending%list(i)%axis=work(i)%axis
            call move_alloc(work(i)%terms,pending%list(i)%terms)
        end do
    contains
        subroutine save(tokens,axis)
            type(span), intent(in) :: tokens
            integer, intent(in) :: axis
            if (tokens%first==0) return
            call read_expression(v,tokens,tree)
            if (tree%status==parse_complete.and.tree%root/=0) call store(tree%root,axis)
        end subroutine
        subroutine store(root,axis)
            integer, intent(in) :: root,axis
            call integer_terms(v,tree,root,work(n+1)%terms)
            ok=allocated(work(n+1)%terms)
            if (.not.ok) return
            n=n+1
            work(n)%axis=axis
        end subroutine
    end subroutine

    subroutine integer_terms(v,tree,root,terms)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: root
        type(bound_term), allocatable, intent(out) :: terms(:)
        type(bound_term) :: stack(128)
        integer :: used
        logical :: ok
        used=0
        ok=.true.
        call emit(root,0)
        if (ok) terms=stack(:used)
    contains
        recursive subroutine emit(k,depth)
            integer, intent(in) :: k,depth
            integer :: child,t
            type(bound_term) :: term
            if (depth>24.or.used>=size(stack)) then
                ok=.false.
                return
            end if
            associate(node=>tree%nodes(k))
                term%op=node%kind
                child=node%child
                select case(node%kind)
                case(name_node)
                    t=node%token
                    if (v%hi(t)-v%lo(t)>len(term%name)) ok=.false.
                    if (ok) call fold_span(v%text,v%lo(t),v%hi(t),term%name)
                case(literal_node)
                    ok=literal_bound(v,span(node%first,node%last),term%value)
                case(group_node,positive)
                    call emit(child,depth+1)
                    return
                case(negative,add,subtract,multiply,divide,power,reference_node)
                    if (node%kind==reference_node) then
                        if (tree%nodes(child)%kind/=name_node) then
                            ok=.false.
                            return
                        end if
                        t=tree%nodes(child)%token
                        term%name=spelling(v%text,v%lo,v%hi,t)
                        if (intrinsic_id(term%name)==0) ok=.false.
                        child=tree%nodes(child)%next
                    end if
                    do while(child/=0.and.ok)
                        call emit(child,depth+1)
                        term%value=term%value+1
                        child=tree%nodes(child)%next
                    end do
                case default
                    ok=.false.
                end select
            end associate
            if (used>=size(stack)) ok=.false.
            if (.not.ok) return
            used=used+1
            stack(used)=term
        end subroutine
    end subroutine

    recursive subroutine resolve_array(v,items,names,ref,info,axes,result,budget,imports)
        integer, intent(inout) :: budget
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
        logical :: specification
        result%rank=info%rank
        if (ref%entity<=0) return
        specification=items(ref%scope)%kind==stmt_function.or.items(ref%scope)%kind==stmt_subroutine
        if (ref%constant_value%first/=0) specification=.false.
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
                    x=integer_expression(v,items,names,ref%scope,span(a%first+2,a%last-1),imports,budget)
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
                result%value(1)=integer_expression(v,items,names,ref%scope,ref%constant_value,imports,budget)
            else if (info%rank==1) then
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
                    if (axes(i)%lower%first/=0) x=integer_expression(v,items,names,ref%scope,axes(i)%lower, &
                        imports,budget,specification=specification)
                    if (axes(i)%upper%first==0.and.iand(info%attributes,ior(is_allocatable,is_pointer))/=0) cycle
                    result%lower(i)=x
                    if (x==unknown_bound.or.axes(i)%upper%first==0) cycle
                    x=integer_expression(v,items,names,ref%scope,axes(i)%upper,imports,budget,specification=specification)
                    if (x/=unknown_bound) result%extent(i)=max(0,x-result%lower(i)+1)
                end do
                if (n==1.and.axes(1)%star/=0.and.result%count>=0) result%extent(1)=result%count
            end if
        end if
        if (result%rank>=0.and.result%corank>=0.and.result%rank+result%corank>15) result%constraint=822
    contains
        recursive subroutine constructor(tokens,owner,values,count)
            type(span), intent(in) :: tokens
            integer, intent(in) :: owner
            integer, intent(out) :: values(15),count
            type(array_info) :: a
            integer :: scalar
            values=unknown_bound
            count=-1
            scalar=integer_expression(v,items,names,owner,tokens,imports,budget,a)
            if (a%rank/=1.or.a%count<0) return
            values=a%value
            count=a%count
        end subroutine

        recursive subroutine bound(tokens,values,count)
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
                dims=declared_shape(items,src)
                if (dims%first/=0.and.src%constant_value%first/=0) then
                    call constructor(src%constant_value,src%scope,values,count)
                    if (count>=0) return
                end if
                if (dims%first/=0) then
                    call literal_extents(v,dims,extent)
                    count=extent(1)
                    values=unknown_bound
                    return
                end if
            else if (tokens%last>t) then
                k=integer_expression(v,items,names,ref%scope,tokens,imports,budget,remote,specification)
                if (remote%rank==1.and.remote%count>=0) then
                    count=remote%count
                    values=remote%value
                else
                    values=k
                end if
                return
            end if
            k=integer_expression(v,items,names,ref%scope,tokens,imports,budget)
            values=k
        end subroutine
    end subroutine
end module
