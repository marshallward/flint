! Optional facts indexed by expression node. The syntax tree stays reusable
! even when a declaration or the meaning of an operator is unknown.
module expression_types
    use expressions
    use expression_regions, only: region_list, collect_regions
    use expansion, only: semantic_source
    use project, only: project_lookup, linked_type
    use declarations, only: spelling
    use syntax, only: statement
    use symbols, only: local_names, entity_ref, same_name, declaration_facts, facts_for, &
                       type_specification, read_specification, unknown, whole, floating, cmplx_type, boolean, string_type, derived
    use bulk_scanner, only: fold_span, lower
    implicit none
    private
    public :: type_fact, infer_types, type_label
    public :: association_table, collect_associations
    public :: unknown, whole, floating, cmplx_type, boolean, string_type, derived
    character(10), parameter :: type_label(0:6)=[character(10):: &
        'unknown','integer','real','complex','logical','character','derived']

    type type_fact
        integer :: category=unknown, rank=-1
        integer :: definition=0, type_name=0
        integer :: index_token=0, associate_token=0
        ! Symbolic selectors are source spellings, not target kind numbers.
        character(63) :: kind=''
        ! Never dereference a project identity as a local statement/token.
        integer :: project_definition=0, kind_owner=0
        logical :: imported=.false., intrinsic_call=.false.
    end type
    type association_table
        type(association_name), allocatable :: names(:)
        type(type_fact), allocatable :: values(:)
        integer :: count=0
    end type
contains
    ! Resolve each selector once, in the enclosing environment. Store only
    ! the result and its visibility interval, never a borrowed tree node.
    subroutine collect_associations(v,st,names,table,lookup)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:)
        type(local_names), intent(in) :: names
        type(association_table), intent(out) :: table
        type(project_lookup), optional, intent(inout) :: lookup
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
                    call infer_types(v,tree,st,st(s)%scope,names,facts,table,lookup)
                    table%values(n+k)=facts(tree%root)
                end associate
            end do
            table%count=needed
        end do
    end subroutine

    subroutine infer_types(v,tree,st,scope,names,facts,aliases,lookup)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        type(statement), intent(in) :: st(0:)
        integer, intent(in) :: scope
        type(local_names), intent(in) :: names
        type(type_fact), allocatable, intent(inout) :: facts(:)
        type(association_table), optional, intent(in) :: aliases
        type(project_lookup), optional, intent(inout) :: lookup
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

        function specification(spec) result(f)
            type(type_specification), intent(in) :: spec
            type(type_fact) :: f
            integer :: k
            f%category=spec%category
            f%type_name=spec%type_name
            k=spec%selector%first
            if (spec%double_precision) then
                f%kind='double'
            else if (spec%default_kind) then
                f%kind='default'
            else if (k/=0.and.k==spec%selector%last) then
                f%kind=selector(v%lo(k),v%hi(k))
            end if
        end function

        function declared(ref) result(f)
            type(entity_ref), intent(in) :: ref
            type(type_fact) :: f
            type(entity_ref) :: def
            type(declaration_facts) :: info
            if (ref%statement==0) return
            info=facts_for(v,st,ref)
            f=specification(info%spec)
            if (f%category==unknown) return
            f%rank=info%rank
            if (f%category==derived) then
                ! Resolve the type in the declaring scope, even when a
                ! local type shadows it at the use site.
                def=names%find(v%text,v%lo,v%hi,v%hash,f%type_name,ref%scope,.true.,derived=.true.)
                f%definition=def%statement
                if (present(lookup)) call lookup%declared_definition(v,ref%statement,f%definition,f%project_definition)
            end if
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
                facts(j)=specification(read_specification(v,tree%nodes(j)%first,t-2))
            else
                outer=visible_name(t)
                facts(j)%category=whole
                if (outer%category==whole) then
                    facts(j)%kind=outer%kind
                    facts(j)%kind_owner=outer%kind_owner
                end if
            end if
            facts(j)%rank=0
            facts(j)%index_token=t
        end subroutine

        function visible_name(t) result(f)
            integer, intent(in) :: t
            type(type_fact) :: f
            type(entity_ref) :: ref
            type(linked_type) :: info
            integer :: k,opening,owner
            ref=names%find(v%text,v%lo,v%hi,v%hash,t,scope,.true.)
            opening=0
            if (present(lookup).and.(ref%scope/=scope.or.ref%statement==0)) &
                call lookup%imported_object(v,scope,t,opening,owner,info)
            if (present(aliases)) then
                if (aliases%count>0) then
                    k=association_at(v,t,scope,names,aliases%names(:aliases%count))
                    if (k/=0) then
                        if (opening>aliases%names(k)%opening.and.opening<aliases%names(k)%closing) k=0
                    end if
                    if (k/=0) then
                        f=aliases%values(k)
                        f%associate_token=aliases%names(k)%token
                        return
                    end if
                end if
            end if
            if (opening==0) then
                f=declared(ref)
                return
            end if
            ! Even an unresolved explicit import hides a host declaration.
            if (owner==0) return
            f=linked_fact(info,owner)
        end function

        function linked_fact(info,owner) result(f)
            type(linked_type), intent(in) :: info
            integer, intent(in) :: owner
            type(type_fact) :: f
            f%imported=.true.
            f%category=info%category
            f%rank=info%rank
            f%project_definition=info%definition
            if (info%default_kind) f%kind='default'
            if (info%double_precision) f%kind='double'
            if (allocated(info%selector)) then
                if (len(info%selector)<=len(f%kind).and.index(info%selector,' ')==0) then
                    f%kind=lower(info%selector)
                    if (index('0123456789',f%kind(:1))==0) f%kind_owner=owner
                end if
            end if
        end function

        function name_type(id) result(f)
            integer, intent(in) :: id
            type(type_fact) :: f
            type(linked_type) :: info
            logical :: found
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
                    if (facts(parent)%definition/=0) then
                        f=declared(names%find(v%text,v%lo,v%hi,v%hash,t,facts(parent)%definition,.false.))
                    else if (facts(parent)%project_definition/=0.and.present(lookup)) then
                        call lookup%component(v,scope,facts(parent)%project_definition,t,info,found)
                        if (found) f=linked_fact(info,facts(parent)%project_definition)
                    end if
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
                if (.not.same_type(f,facts(j))) then
                    f=type_fact(rank=1)
                    return
                end if
                if (.not.same_kind(f,facts(j))) f%kind=''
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
                        if (.not.same_type(f,facts(j))) then
                            f=type_fact()
                            return
                        end if
                        if (.not.same_kind(f,facts(j))) f%kind=''
                        if (f%rank/=facts(j)%rank) f%rank=-1
                    end if
                end if
                k=tree%nodes(j)%next
                if (k==0) exit
                j=tree%nodes(k)%next
                if (j==0) j=k
            end do
        end function

        logical function same_type(a,b)
            type(type_fact), intent(in) :: a,b
            same_type=a%category==b%category.and.a%project_definition==b%project_definition
            if (.not.same_type.or.a%category/=derived.or.a%project_definition/=0) return
            same_type=a%definition==b%definition
            if (.not.same_type.or.a%definition/=0) return
            same_type=.false.
            if (a%type_name/=0.and.b%type_name/=0) &
                same_type=same_name(v%text,v%lo,v%hi,v%hash,a%type_name,b%type_name)
        end function

        logical function same_kind(a,b)
            type(type_fact), intent(in) :: a,b
            same_kind=a%kind==b%kind.and.a%kind_owner==b%kind_owner
        end function

        ! Resolve the designator before applying any result rule. Only
        ! the reference has the result type, never the procedure name.
        function intrinsic_result(id,base) result(f)
            integer, intent(in) :: id,base
            type(type_fact) :: f
            integer :: t,p,j,slot,actual(3)
            character(16) :: name,dummy(3),key
            logical :: keyword
            if (tree%nodes(base)%kind/=name_node) return
            if (facts(base)%associate_token/=0.or.facts(base)%index_token/=0) return
            if (facts(base)%imported) return
            p=tree%nodes(id)%parent
            if (p/=0) then
                if (tree%nodes(p)%kind==component_node.and.tree%nodes(p)%child/=id) return
            end if
            t=tree%nodes(base)%token
            name=word(t)
            dummy=''
            select case(name)
            case ('present','abs')
                dummy(1)='a'
            case ('sqrt')
                dummy(1)='x'
            case ('real','int')
                dummy(1)='a'
                dummy(2)='kind'
            case ('any')
                dummy(1)='mask'
                dummy(2)='dim'
            case ('allocated')
                ! Both ARRAY and SCALAR are standard dummy names.
                dummy(1)='array'
            case ('associated')
                dummy(1)='pointer'
                dummy(2)='target'
            case ('trim')
                dummy(1)='string'
            case ('size')
                dummy(1)='array'
                dummy(2)='dim'
                dummy(3)='kind'
            case ('max','min')
                ! Variable length list handled below.
            case default
                return
            end select
            if (.not.names%allows_intrinsic(v,st,t,scope)) return
            if (present(lookup)) then
                if (.not.lookup%allows_intrinsic(v,scope,trim(name))) return
            end if
            if (name=='max'.or.name=='min') then
                f=extremum(base)
                return
            end if
            ! Map positional and keyword arguments to their value nodes.
            keyword=.false.
            actual=0
            slot=0
            j=tree%nodes(base)%next
            do while(j/=0)
                select case(tree%nodes(j)%kind)
                case (triplet_node)
                    return
                case (keyword_node)
                    keyword=.true.
                    key=word(tree%nodes(j)%token)
                    if (name=='allocated'.and.key=='scalar') key='array'
                    if (key=='') return
                    do slot=1,size(dummy)
                        if (key==dummy(slot)) exit
                    end do
                    if (slot>size(dummy)) return
                case default
                    if (keyword.or.slot==size(dummy)) return
                    slot=slot+1
                    if (dummy(slot)=='') return
                end select
                if (actual(slot)/=0) return
                actual(slot)=j
                if (keyword) actual(slot)=tree%nodes(j)%child
                j=tree%nodes(j)%next
            end do
            if (actual(1)==0) return
            associate(arg=>facts(actual(1)))
            select case(name)
            case ('trim')
                if (arg%category/=unknown.and.arg%category/=string_type) return
                if (arg%rank>0) return
                f=type_fact(string_type,0,kind=arg%kind,kind_owner=arg%kind_owner)
            case ('size')
                f=type_fact(whole,0,kind=result_kind(actual(3)))
            case ('abs','sqrt')
                if (arg%category>cmplx_type) return
                if (name=='sqrt'.and.arg%category==whole) return
                f=type_fact(arg%category,arg%rank,kind=arg%kind,kind_owner=arg%kind_owner)
                if (name=='abs'.and.arg%category==cmplx_type) f%category=floating
            case ('real','int')
                if (arg%category>cmplx_type) return
                f=type_fact(merge(floating,whole,name=='real'),arg%rank,kind=result_kind(actual(2)))
                ! Without KIND, REAL of a complex argument preserves
                ! its component kind. An unknown argument may be complex.
                if (name=='real'.and.actual(2)==0) then
                    if (arg%category==cmplx_type.or.arg%category==unknown) then
                        f%kind=arg%kind
                        f%kind_owner=arg%kind_owner
                    end if
                end if
            case ('any')
                if (arg%category/=unknown.and.arg%category/=boolean) return
                if (arg%rank==0) return
                f=type_fact(boolean,0,kind=arg%kind,kind_owner=arg%kind_owner)
                if (actual(2)/=0) then
                    f%rank=-1
                    if (arg%rank>0) f%rank=arg%rank-1
                end if
            case default
                f=type_fact(boolean,0,kind='default')
            end select
            end associate
            f%intrinsic_call=.true.
        end function

        ! KIND specifies a value, not the kind of the argument. Preserve
        ! simple selectors without evaluating expressions or target kinds.
        function result_kind(j) result(key)
            integer, intent(in) :: j
            character(63) :: key
            key='default'
            if (j==0) return
            key=''
            associate(n=>tree%nodes(j))
                if (n%kind==name_node.or.(n%kind==literal_node.and.facts(j)%category==whole)) &
                    key=selector(v%lo(n%token),v%hi(n%token))
            end associate
        end function

        ! MIN and MAX have required A1 and A2 and optional A3, A4, ...
        ! Fold characteristics only; scalar actuals broadcast to array rank.
        function extremum(base) result(f)
            integer, intent(in) :: base
            type(type_fact) :: f,common
            integer :: j,k,positional,rank,digit
            integer(selected_int_kind(16)) :: slot
            logical :: keyword,required(2),unknown_rank
            character(16) :: key
            positional=0
            keyword=.false.
            required=.false.
            unknown_rank=.false.
            rank=0
            j=tree%nodes(base)%next
            do while(j/=0)
                if (tree%nodes(j)%kind==triplet_node) return
                if (tree%nodes(j)%kind==keyword_node) then
                    keyword=.true.
                    key=word(tree%nodes(j)%token)
                    if (key(:1)/='a'.or.index('123456789',key(2:2))==0) return
                    slot=0
                    do k=2,len_trim(key)
                        digit=index('0123456789',key(k:k))-1
                        if (digit<0) return
                        slot=10*slot+digit
                    end do
                    if (slot<=positional) return
                    ! Check duplicates without limiting the positional list
                    ! or allocating a table indexed by a user-supplied suffix.
                    k=tree%nodes(base)%next
                    do while(k/=j)
                        if (tree%nodes(k)%kind==keyword_node) then
                            if (word(tree%nodes(k)%token)==key) return
                        end if
                        k=tree%nodes(k)%next
                    end do
                    if (slot<=2) required(slot)=.true.
                else
                    if (keyword) return
                    positional=positional+1
                    if (positional<=2) required(positional)=.true.
                end if
                associate(arg=>facts(j))
                    if (arg%category/=whole.and.arg%category/=floating.and.arg%category/=string_type) return
                    if (common%category==unknown) then
                        common=arg
                    else
                        if (common%category/=arg%category) return
                        if (.not.same_kind(common,arg)) then
                            common%kind=''
                            common%kind_owner=0
                        end if
                    end if
                    if (arg%rank<0) unknown_rank=.true.
                    if (arg%rank>0) then
                        if (rank>0.and.rank/=arg%rank) return
                        rank=arg%rank
                    end if
                end associate
                j=tree%nodes(j)%next
            end do
            if (.not.all(required)) return
            if (rank==0.and.unknown_rank) rank=-1
            f=type_fact(common%category,rank,kind=common%kind,kind_owner=common%kind_owner,intrinsic_call=.true.)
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
                if (same_kind(a,b).or.(y==whole.and.(x/=whole.or.op==power))) then
                    f%kind=a%kind
                    f%kind_owner=a%kind_owner
                else if (x==whole.and.y/=whole) then
                    f%kind=b%kind
                    f%kind_owner=b%kind_owner
                end if
            case (eq,ne,lt,le,gt,ge)
                if (x==boolean.or.y==boolean) return
                if ((x==string_type).neqv.(y==string_type)) return
                if ((x==cmplx_type.or.y==cmplx_type).and.op/=eq.and.op/=ne) return
                f%category=boolean
                f%kind='default'
            case (concat)
                if (x/=string_type.or.y/=string_type) return
                f%category=string_type
                if (same_kind(a,b)) then
                    f%kind=a%kind
                    f%kind_owner=a%kind_owner
                end if
            case (logical_and,logical_or,equivalent,inequivalent)
                if (x/=boolean.or.y/=boolean) return
                f%category=boolean
                if (same_kind(a,b)) then
                    f%kind=a%kind
                    f%kind_owner=a%kind_owner
                end if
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
                    f=intrinsic_result(id,a)
                    if (f%intrinsic_call) then
                        facts(a)=type_fact()
                    else
                        f=selected(a)
                        f%intrinsic_call=.false.
                    end if
                case (conditional_node)
                    f=alternatives(a)
                case (array_node,implied_do_node)
                    f=sequence(a)
                    ! An implied DO contributes values, not an array expression.
                    if (node%kind==implied_do_node) f%rank=-1
                case (type_spec_node)
                    f=specification(read_specification(v,node%first,node%last))
                case (complex_node)
                    f=type_fact(cmplx_type,0)
                    b=tree%nodes(a)%next
                    ! Two integer parts imply default real components.
                    ! Never order two distinct symbolic real kinds.
                    if (facts(a)%category==whole.and.facts(b)%category==whole) then
                        f%kind='default'
                    else if (facts(a)%category==floating.and.(facts(b)%category==whole.or. &
                             (facts(b)%category==floating.and.same_kind(facts(a),facts(b))))) then
                        f%kind=facts(a)%kind
                        f%kind_owner=facts(a)%kind_owner
                    else if (facts(a)%category==whole.and.facts(b)%category==floating) then
                        f%kind=facts(b)%kind
                        f%kind_owner=facts(b)%kind_owner
                    end if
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
