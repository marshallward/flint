! Optional facts indexed by expression node. The syntax tree stays reusable
! even when a declaration or the meaning of an operator is unknown.
module expression_types
    use expressions
    use expression_regions, only: region_list, collect_regions
    use expansion, only: semantic_source
    use declarations, only: spelling, group_end
    use syntax, only: statement
    use symbols, only: local_names, entity_ref, same_name
    use bulk_scanner, only: fold_span
    implicit none
    private
    public :: type_fact, infer_types, type_label
    public :: association_table, collect_associations
    integer, parameter, public :: unknown=0, whole=1, floating=2, cmplx_type=3, boolean=4, string_type=5, derived=6
    character(10), parameter :: type_label(0:6)=[character(10):: &
        'unknown','integer','real','complex','logical','character','derived']

    type type_fact
        integer :: category=unknown, rank=-1
        integer :: definition=0, type_name=0
        integer :: index_token=0, associate_token=0
        ! Symbolic selectors are source spellings, not target kind numbers.
        character(63) :: kind=''
    end type
    type association_table
        type(association_name), allocatable :: names(:)
        type(type_fact), allocatable :: values(:)
        integer :: count=0
    end type
contains
    ! Resolve each selector once, in the enclosing environment. Store only
    ! the result and its visibility interval, never a borrowed tree node.
    subroutine collect_associations(v,st,names,table)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:)
        type(local_names), intent(in) :: names
        type(association_table), intent(out) :: table
        type(association_table) :: more
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        type(region_list) :: regions
        integer :: s,k,n,needed
        do s=1,size(v%stmt)-1
            if (st(s)%kind/='associate'.or.st(s)%closing<=s) cycle
            call collect_regions(v,s,st(s),regions)
            if (regions%count==0) cycle
            n=table%count
            needed=n+regions%count
            if (.not.allocated(table%names)) allocate(table%names(max(8,needed)),table%values(max(8,needed)))
            if (needed>size(table%names)) then
                allocate(more%names(2*needed),more%values(2*needed))
                more%names(:n)=table%names(:n)
                more%values(:n)=table%values(:n)
                call move_alloc(more%names,table%names)
                call move_alloc(more%values,table%values)
            end if
            do k=1,regions%count
                associate(r=>regions%items(k))
                    table%names(n+k)=association_name(r%associate_name,s,st(s)%closing)
                    call read_expression(v,r%tokens,tree)
                    if (tree%root==0) cycle
                    call infer_types(v,tree,st,st(s)%scope,names,facts,table)
                    table%values(n+k)=facts(tree%root)
                end associate
            end do
            table%count=needed
        end do
    end subroutine

    subroutine infer_types(v,tree,st,scope,names,facts,aliases)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        type(statement), intent(in) :: st(0:)
        integer, intent(in) :: scope
        type(local_names), intent(in) :: names
        type(type_fact), allocatable, intent(inout) :: facts(:)
        type(association_table), optional, intent(in) :: aliases
        integer :: i,p,nested,controls(max_depth)

        if (tree%root==0) return
        if (allocated(facts)) then
            if (size(facts)<tree%count) deallocate(facts)
        end if
        if (.not.allocated(facts)) allocate(facts(max(16,2*tree%count)))
        facts(:tree%count)=type_fact()
        ! Iterative postorder: list parents can precede children in storage,
        ! and left-associative arithmetic chains have no fixed depth limit.
        nested=0
        i=tree%root
        do
            do while(tree%nodes(i)%child/=0)
                if (tree%nodes(i)%kind==implied_do_node) call enter_index(i)
                i=tree%nodes(i)%child
            end do
            do
                if (tree%nodes(i)%kind==implied_do_node) nested=nested-1
                call evaluate(i)
                p=tree%nodes(i)%parent
                if (p==0) return
                if (tree%nodes(p)%kind==component_node) call append_part(p,i)
                if (tree%nodes(i)%next/=0) exit
                i=p
            end do
            i=tree%nodes(i)%next
        end do
    contains
        function word(t) result(key)
            integer, intent(in) :: t
            character(16) :: key
            key=spelling(v%text,v%lo,v%hi,t)
        end function

        function selector(a,b) result(key)
            integer, intent(in) :: a,b
            character(63) :: key
            key=''
            if (b>a.and.b-a<=len(key)) call fold_span(v%text,a,b,key)
        end function

        integer function dimensions(a,b) result(rank)
            integer, intent(in) :: a,b
            integer :: j,level
            rank=-1
            if (a+1>=b) return
            if (word(a+1)=='..'.or.word(a+1)=='.') return
            level=0
            rank=1
            do j=a+1,b-1
                select case(word(j))
                case ('(','[','(/')
                    level=level+1
                case (')',']','/)')
                    level=level-1
                case (',')
                    if (level==0) rank=rank+1
                end select
            end do
        end function

        function specification(a,b) result(f)
            integer, intent(in) :: a,b
            type(type_fact) :: f
            integer :: k
            select case(word(a))
            case ('integer')
                f%category=whole
            case ('real','double','doubleprecision')
                f%category=floating
            case ('complex')
                f%category=cmplx_type
            case ('logical')
                f%category=boolean
            case ('character')
                f%category=string_type
            case default
                return
            end select
            if (word(a)=='double'.or.word(a)=='doubleprecision') then
                f%kind='double'
            else if (a==b) then
                f%kind='default'
            else if (f%category/=string_type) then
                k=a+2
                if (k+2<b) then
                    if (word(k)=='kind'.and.word(k+1)=='=') k=k+2
                end if
                if (k==b-1) f%kind=selector(v%lo(k),v%hi(k))
            end if
        end function

        function declared(t,owner,host) result(f)
            integer, intent(in) :: t,owner
            logical, intent(in) :: host
            type(type_fact) :: f
            type(entity_ref) :: ref,def
            integer :: j,a,b
            ref=names%find(v%text,v%lo,v%hi,v%hash,t,owner,host)
            if (ref%statement==0) return
            associate(d=>st(ref%statement)%decl)
                a=d%spec%first
                b=d%spec%last
                if (word(a)=='type'.or.word(a)=='class') then
                    if (b<a+3) return
                    if (v%hash(a+2)==0) return
                    f%category=derived
                    f%type_name=a+2
                    ! Resolve in the declaring scope, even when a local
                    ! type of the same name shadows it at the use site.
                    def=names%find(v%text,v%lo,v%hi,v%hash,a+2,ref%scope,.true.,derived=.true.)
                    f%definition=def%statement
                else
                    f=specification(a,b)
                    if (f%category==unknown) return
                end if
                if (ref%callable) return
                f%rank=0
                do j=1,size(d%attributes)
                    a=d%attributes(j)%first
                    select case(word(a))
                    case ('dimension')
                        f%rank=dimensions(a+1,d%attributes(j)%last)
                    case ('rank')
                        f%rank=-1
                    end select
                end do
                a=ref%name+1
                b=d%entities(ref%entity)%tokens%last
                if (a<=b) then
                    if (word(a)=='(') f%rank=dimensions(a,group_end(v%text,v%lo,v%hi,a,b))
                end if
            end associate
        end function

        function literal(t,last) result(f)
            integer, intent(in) :: t,last
            type(type_fact) :: f
            integer :: j
            character :: ch
            if (word(t)=='.true.'.or.word(t)=='.false.') then
                f=type_fact(boolean,0,kind='default')
                if (last>t) f%kind=selector(v%lo(last)+1,v%hi(last))
                return
            end if
            if (last/=t) return ! BOZ literal
            ch=v%text(v%hi(t))
            if (ch=="'".or.ch=='"') then
                f=type_fact(string_type,0,kind='default')
                do j=v%lo(t)+1,v%hi(t)
                    if (v%text(j)=='"'.or.v%text(j)=="'") exit
                    if (v%text(j)=='_') f%kind=selector(v%lo(t),j-1)
                end do
                return
            end if
            f=type_fact(whole,0,kind='default')
            do j=v%lo(t)+1,v%hi(t)
                select case(v%text(j))
                case ('_')
                    f%kind=selector(j,v%hi(t))
                    exit
                case ('.','e','E')
                    f%category=floating
                case ('d','D')
                    f%category=floating
                    f%kind='double'
                case ('q','Q')
                    f%category=floating
                    f%kind=''
                end select
            end do
        end function

        subroutine append_part(chain,part)
            integer, intent(in) :: chain,part
            integer :: rank
            rank=facts(chain)%rank
            facts(chain)=facts(part)
            if (tree%nodes(chain)%child==part) return
            if (rank<0.or.(rank>0.and.facts(part)%rank/=0)) then
                facts(chain)%rank=-1
            else if (rank>0) then
                facts(chain)%rank=rank
            end if
        end subroutine

        ! R782-R784 and 19.4: the final control introduces a statement
        ! entity visible even in the values preceding it. Its token is
        ! distinct from any enclosing declaration supplying the kind.
        subroutine enter_index(id)
            integer, intent(in) :: id
            integer :: j,t
            type(type_fact) :: outer
            j=tree%nodes(id)%child
            do while(tree%nodes(j)%next/=0)
                j=tree%nodes(j)%next
            end do
            nested=nested+1
            controls(nested)=j
            t=tree%nodes(j)%token
            if (tree%nodes(j)%first<t) then
                facts(j)=specification(tree%nodes(j)%first,t-2)
            else
                outer=visible_name(t)
                facts(j)%category=whole
                if (outer%category==whole) facts(j)%kind=outer%kind
            end if
            facts(j)%rank=0
            facts(j)%index_token=t
        end subroutine

        function visible_name(t) result(f)
            integer, intent(in) :: t
            type(type_fact) :: f
            integer :: k
            if (present(aliases)) then
                if (aliases%count>0) then
                    k=association_at(v,t,scope,names,aliases%names(:aliases%count))
                    if (k/=0) then
                        f=aliases%values(k)
                        f%associate_token=aliases%names(k)%token
                        return
                    end if
                end if
            end if
            f=declared(t,scope,.true.)
        end function

        function name_type(id) result(f)
            integer, intent(in) :: id
            type(type_fact) :: f
            integer :: parent,part,t,j
            t=tree%nodes(id)%token
            part=id
            parent=tree%nodes(part)%parent
            if (parent/=0) then
                if (tree%nodes(parent)%kind==type_spec_node) return
                if (tree%nodes(parent)%kind==reference_node.and.tree%nodes(parent)%child==id) then
                    part=parent
                    parent=tree%nodes(part)%parent
                end if
            end if
            if (parent/=0) then
                if (tree%nodes(parent)%kind==component_node.and.tree%nodes(parent)%child/=part) then
                    if (facts(parent)%definition/=0) f=declared(t,facts(parent)%definition,.false.)
                    return
                end if
            end if
            do j=nested,1,-1
                if (same_name(v%text,v%lo,v%hi,v%hash,t,facts(controls(j))%index_token)) then
                    f=facts(controls(j))
                    return
                end if
            end do
            f=visible_name(t)
        end function

        function sequence(a) result(f)
            integer, intent(in) :: a
            type(type_fact) :: f
            integer :: j
            f=facts(a)
            f%rank=1
            f%index_token=0
            if (tree%nodes(a)%kind==type_spec_node) return
            j=tree%nodes(a)%next
            do while(j/=0)
                if (tree%nodes(j)%kind==control_node) exit
                if (f%category/=facts(j)%category.or.f%definition/=facts(j)%definition) then
                    f=type_fact(rank=1)
                    return
                end if
                if (f%kind/=facts(j)%kind) f%kind=''
                j=tree%nodes(j)%next
            end do
        end function

        ! C1004: keep only facts shared by the alternatives. Conditions
        ! never supply a result type, even when they are literal constants.
        function alternatives(test) result(f)
            integer, intent(in) :: test
            type(type_fact) :: f
            integer :: j,k
            logical :: seen
            seen=.false.
            j=tree%nodes(test)%next
            do
                if (tree%nodes(j)%kind/=absent_node) then
                    if (.not.seen) then
                        f=facts(j)
                        seen=.true.
                    else
                        if (f%category/=facts(j)%category.or.f%definition/=facts(j)%definition) then
                            f=type_fact()
                            return
                        end if
                        if (f%category==derived.and.f%definition==0) then
                            if (.not.same_name(v%text,v%lo,v%hi,v%hash,f%type_name,facts(j)%type_name)) then
                                f=type_fact()
                                return
                            end if
                        end if
                        if (f%kind/=facts(j)%kind) f%kind=''
                        if (f%rank/=facts(j)%rank) f%rank=-1
                    end if
                end if
                k=tree%nodes(j)%next
                if (k==0) exit
                j=tree%nodes(k)%next
                if (j==0) j=k
            end do
        end function

        function selected(base) result(f)
            integer, intent(in) :: base
            type(type_fact) :: f
            integer :: j,count,rank
            f=facts(base)
            j=tree%nodes(base)%next
            if (f%rank==0.and.f%category==string_type.and.j/=0) then
                if (tree%nodes(j)%kind==triplet_node.and.tree%nodes(j)%next==0) return
            end if
            count=0
            rank=0
            f%rank=-1
            do while(j/=0)
                count=count+1
                if (tree%nodes(j)%kind==triplet_node) then
                    rank=rank+1
                else if (facts(j)%category==whole.and.facts(j)%rank>=0.and.facts(j)%rank<=1) then
                    rank=rank+facts(j)%rank
                else
                    return
                end if
                j=tree%nodes(j)%next
            end do
            if (count>0.and.count==facts(base)%rank) f%rank=rank
        end function

        function binary(op,a,b) result(f)
            integer, intent(in) :: op
            type(type_fact), intent(in) :: a,b
            type(type_fact) :: f
            integer :: x,y
            x=a%category
            y=b%category
            if (x==unknown.or.y==unknown.or.x==derived.or.y==derived) return
            select case(op)
            case (power,multiply,divide,add,subtract)
                if (x>cmplx_type.or.y>cmplx_type) return
                f%category=max(x,y)
                if (a%kind==b%kind) f%kind=a%kind
                if (x==whole.and.y/=whole) f%kind=b%kind
                if (y==whole.and.(x/=whole.or.op==power)) f%kind=a%kind
            case (eq,ne,lt,le,gt,ge)
                if (x==boolean.or.y==boolean) return
                if ((x==string_type).neqv.(y==string_type)) return
                if ((x==cmplx_type.or.y==cmplx_type).and.op/=eq.and.op/=ne) return
                f%category=boolean
                f%kind='default'
            case (concat)
                if (x/=string_type.or.y/=string_type) return
                f%category=string_type
                if (a%kind==b%kind) f%kind=a%kind
            case (logical_and,logical_or,equivalent,inequivalent)
                if (x/=boolean.or.y/=boolean) return
                f%category=boolean
                if (a%kind==b%kind) f%kind=a%kind
            case default
                return
            end select
            if (a%rank<0.or.b%rank<0) return
            if (a%rank==0.or.b%rank==0.or.a%rank==b%rank) f%rank=max(a%rank,b%rank)
        end function

        subroutine evaluate(id)
            integer, intent(in) :: id
            integer :: a,b
            associate(node=>tree%nodes(id),f=>facts(id))
                a=node%child
                select case(node%kind)
                case (name_node)
                    f=name_type(id)
                case (literal_node)
                    f=literal(node%first,node%last)
                case (group_node,keyword_node)
                    f=facts(a)
                case (positive,negative)
                    if (facts(a)%category<=cmplx_type) f=facts(a)
                case (logical_not)
                    if (facts(a)%category==boolean) f=facts(a)
                case (reference_node)
                    f=selected(a)
                case (conditional_node)
                    f=alternatives(a)
                case (array_node,implied_do_node)
                    f=sequence(a)
                    ! An implied DO contributes values, not an array expression.
                    if (node%kind==implied_do_node) f%rank=-1
                case (type_spec_node)
                    f=specification(node%first,node%last)
                case (complex_node)
                    f=type_fact(cmplx_type,0)
                case (power,multiply,divide,add,subtract,concat,eq,ne,lt,le,gt,ge, &
                      logical_and,logical_or,equivalent,inequivalent)
                    b=tree%nodes(a)%next
                    f=binary(node%kind,facts(a),facts(b))
                end select
                if (node%kind/=name_node.and.node%kind/=control_node) f%index_token=0
                if (node%kind/=name_node) f%associate_token=0
            end associate
        end subroutine
    end subroutine
end module
