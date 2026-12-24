! Result characteristics for supported intrinsic references.
module intrinsic_types
    use type_facts, only: type_fact, same_kind, selector
    use expressions, only: expression_tree, name_node, literal_node, keyword_node, triplet_node, component_node
    use symbols, only: local_names, unknown, whole, floating, cmplx_type, boolean, string_type, derived
    use syntax, only: statement
    use declarations, only: spelling
    use semantic_views, only: semantic_source
    use project, only: project_lookup, name_set => names
    implicit none
    private
    public :: resolve_intrinsic, intrinsic_result
contains
    ! Resolve the designator before applying any result rule. Only
    ! the reference has the result type, never the procedure name.
    function resolve_intrinsic(v,tree,st,scope,names,designator,lookup,id) result(name)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        type(statement), intent(in) :: st(0:)
        integer, intent(in) :: scope
        type(local_names), intent(in) :: names
        type(type_fact), intent(in) :: designator
        type(project_lookup), optional, intent(inout) :: lookup
        integer, intent(in) :: id
        integer :: t,p,base
        character(16) :: key,name
        name=''
        base=tree%nodes(id)%child
        if (tree%nodes(base)%kind/=name_node) return
        if (designator%associate_token/=0.or.designator%index_token/=0) return
        p=tree%nodes(id)%parent
        if (p/=0) then
            if (tree%nodes(p)%kind==component_node.and.tree%nodes(p)%child/=id) return
        end if
        t=tree%nodes(base)%token
        key=spelling(v%text,v%lo,v%hi,t)
        select case(key)
        case ('present','abs','sqrt','real','int','any','allocated','associated','trim','size','max','min','null', &
              'lcobound','ucobound','this_image','num_images','image_index')
            if (.not.names%allows_intrinsic(v,st,t,scope,present(lookup))) return
            if (present(lookup)) then
                if (.not.lookup%allows_intrinsic(v,scope,trim(key))) return
            end if
            name=key
        end select
    end function

    ! The generic is already bound. An unknown or context-dependent result
    ! (e.g. NULL without MOLD) does not undo that binding.
    function intrinsic_result(name,v,tree,scope,names,facts,base) result(f)
        character(*), intent(in) :: name
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: scope,base
        type(local_names), intent(in) :: names
        type(type_fact), intent(in) :: facts(:)
        type(type_fact) :: f
        integer :: j,slot,actual(3)
        character(16) :: dummy(3),key
        logical :: keyword,by_name(3)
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
        case ('lcobound','ucobound')
            dummy=[character(16)::'coarray','dim','kind']
        case ('image_index')
            dummy=[character(16)::'coarray','sub','team']
        case ('num_images')
            dummy(1)='team'
        case ('this_image')
            dummy=[character(16)::'coarray','dim','team']
        case ('max','min')
            f=extremum(base)
            return
        case default
            return
        end select
        ! Map positional and keyword arguments to their value nodes.
        keyword=.false.
        by_name=.false.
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
                if ((name=='image_index'.or.name=='num_images').and.key=='team_number') key='team'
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
            by_name(slot)=keyword
            if (keyword) actual(slot)=tree%nodes(j)%child
            j=tree%nodes(j)%next
        end do
        select case(name)
        case ('num_images')
            f=type_fact(whole,0,kind='default')
            return
        case ('image_index')
            if (actual(1)/=0.and.actual(2)/=0) f=type_fact(whole,0,kind='default')
            return
        case ('this_image')
            ! With two positional operands the second can be DIM or
            ! TEAM. With one, a scalar derived object may itself be TEAM.
            if (actual(1)==0.and.actual(2)/=0) return
            f=type_fact(whole,0,kind='default')
            if (actual(1)==0) return
            if (actual(2)/=0) then
                if (by_name(2).or.actual(3)/=0) return
                select case(facts(actual(2))%category)
                case (whole)
                case (derived)
                    f%rank=1
                case default
                    f%rank=-1
                end select
            else
                f%rank=1
                if (.not.by_name(1).and.actual(3)==0) then
                    associate(a=>facts(actual(1)))
                        if (a%rank<=0.and.(a%category==unknown.or.a%category==derived)) f%rank=-1
                    end associate
                end if
            end if
            return
        end select
        if (actual(1)==0) return
        associate(arg=>facts(actual(1)))
        select case(name)
        case ('trim')
            if (arg%category/=unknown.and.arg%category/=string_type) return
            if (arg%rank>0) return
            f=type_fact(string_type,0,kind=arg%kind,kind_owner=arg%kind_owner)
        case ('size','lcobound','ucobound')
            f=type_fact(whole,0,kind=result_kind(actual(3)))
            if (name/='size'.and.actual(2)==0) f%rank=1
            if (actual(3)/=0) f%kind_owner=names%kind_origin(v,scope,f%kind)
        case ('abs','sqrt')
            if (arg%category>cmplx_type) return
            if (name=='sqrt'.and.arg%category==whole) return
            f=type_fact(arg%category,arg%rank,kind=arg%kind,kind_owner=arg%kind_owner)
            if (name=='abs'.and.arg%category==cmplx_type) f%category=floating
        case ('real','int')
            if (arg%category>cmplx_type) return
            f=type_fact(merge(floating,whole,name=='real'),arg%rank,kind=result_kind(actual(2)))
            if (actual(2)/=0) f%kind_owner=names%kind_origin(v,scope,f%kind)
            ! Without KIND, REAL of a complex argument preserves
            ! its component kind. An unknown argument may be complex.
            if (name=='real'.and.actual(2)==0) then
                if (arg%category==cmplx_type.or.(arg%category==unknown.and. &
                    tree%nodes(actual(1))%kind/=literal_node)) then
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
    contains
        function word(t) result(key)
            integer, intent(in) :: t
            character(16) :: key
            key=spelling(v%text,v%lo,v%hi,t)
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
                    key=selector(v,v%lo(n%token),v%hi(n%token))
            end associate
        end function

        ! MIN and MAX have required A1 and A2 and optional A3, A4, ...
        ! Fold characteristics only; scalar actuals broadcast to array rank.
        function extremum(base) result(f)
            integer, intent(in) :: base
            type(type_fact) :: f,common
            type(name_set) :: keywords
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
                    ! Allocate only for keyword calls, by count rather
                    ! than by the largest user-supplied suffix.
                    k=keywords%n
                    call keywords%add(key)
                    if (keywords%n==k) return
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
            f=type_fact(common%category,rank,kind=common%kind,kind_owner=common%kind_owner)
        end function
    end function
end module
