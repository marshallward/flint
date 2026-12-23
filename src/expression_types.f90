! Optional facts indexed by expression node. The syntax tree stays reusable
! even when a declaration or the meaning of an operator is unknown.
module expression_types
    use flint_lexical, only: lexical_form, describe_atom, integer_rule, real_rule, character_rule, logical_rule, &
                             binary_rule, octal_rule, hex_rule
    use expressions
    use type_facts, only: type_fact, reference_binding, same_kind, selector
    use intrinsic_types, only: resolve_intrinsic, intrinsic_result
    use symbols, only: data_binding, intrinsic_binding, procedure_binding
    use symbols, only: complex_part_binding, type_parameter_binding
    use expression_regions, only: region_list, collect_regions
    use concurrent_syntax, only: concurrent_header, read_concurrent
    use expansion, only: semantic_source
    use project, only: project_lookup, linked_type
    use declarations, only: spelling, span
    use syntax, only: statement
    use symbols, only: local_names, entity_ref, same_name, declaration_facts, facts_for, &
                       type_specification, read_specification, unknown, whole, floating, cmplx_type, boolean, string_type, derived
    use bulk_scanner, only: lower
    use flint_statements, only: stmt_associate, stmt_change, stmt_data, stmt_do, stmt_forall, stmt_forall_stmt, &
        stmt_select
    implicit none
    private
    public :: type_fact, reference_binding, infer_types, type_label
    public :: association_table, collect_associations
    public :: unknown, whole, floating, cmplx_type, boolean, string_type, derived
    character(10), parameter :: type_label(0:6)=[character(10):: &
        'unknown','integer','real','complex','logical','character','derived']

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
        type(concurrent_header) :: header
        integer :: s,k,n,needed,t,alias,closing
        do s=1,size(v%stmt)-1
            closing=st(s)%closing
            if (st(s)%kind == stmt_forall_stmt .or. st(s)%kind == stmt_data) closing = s
            if (closing<s) cycle
            n=table%count
            alias=0
            select case(st(s)%kind)
            case (stmt_data)
                call collect_regions(v,s,st(s),regions)
                if (regions%nloops==0.or.regions%coverage/='complete') cycle
                needed=n+regions%nloops
            case (stmt_do, stmt_forall, stmt_forall_stmt)
                call read_concurrent(v,s,st(s),header)
                if (.not.header%complete) cycle
                needed=n+size(header%controls)
            case (stmt_associate, stmt_change)
                call collect_regions(v,s,st(s),regions)
                needed=n
                do k=1,regions%count
                    if (regions%items(k)%associate_name/=0) needed=needed+1
                end do
                if (needed==n) cycle
            case (stmt_select)
                ! SELECT TYPE/RANK aliases hide outer names throughout
                ! the construct, even before guard refinement is available.
                t=st(s)%code+1
                if (t+2>v%stmt(s+1)) cycle
                if (spelling(v%text,v%lo,v%hi,t)/='(') t=t+1
                if (t+2>v%stmt(s+1)) cycle
                if (spelling(v%text,v%lo,v%hi,t)/='('.or.v%hash(t+1)==0) cycle
                if (spelling(v%text,v%lo,v%hi,t+2)/='=>') cycle
                alias=t+1
                needed=n+1
            case default
                cycle
            end select
            if (.not.allocated(table%names)) allocate(table%names(max(8,needed)),table%values(max(8,needed)))
            if (needed>size(table%names)) then
                allocate(more%names(2*needed),more%values(2*needed))
                more%names(:n)=table%names(:n)
                more%values(:n)=table%values(:n)
                call move_alloc(more%names,table%names)
                call move_alloc(more%values,table%values)
            end if
            if (st(s)%kind == stmt_do .or. st(s)%kind == stmt_forall .or. &
                st(s)%kind == stmt_forall_stmt .or. st(s)%kind == stmt_data) then
                ! 19.4: inherit only integer kind from the enclosing
                ! environment. Expose all controls together, even for
                ! a FORALL whose assignment is on the same statement.
                do k=1,needed-n
                    if (st(s)%kind == stmt_data) then
                        associate(loop=>regions%loops(k))
                            t=loop%variable
                            header%integer_spec=loop%integer_spec
                            table%names(n+k)=association_name(t,s,s,.true.,loop%tokens%first,loop%tokens%last)
                        end associate
                    else
                        t=header%controls(k)%name
                        table%names(n+k)=association_name(t,s,closing,.true.)
                    end if
                    associate(f=>table%values(n+k),spec=>header%integer_spec)
                        if (spec%first/=0) then
                            f=specification(v,names,read_specification(v,spec%first,spec%last),st(s)%scope)
                        else
                            call read_expression(v,span(t,t),tree)
                            if (tree%root/=0) then
                                call infer_types(v,tree,st,st(s)%scope,names,facts,table,lookup)
                                if (facts(tree%root)%category==whole) then
                                    f%kind=facts(tree%root)%kind
                                    f%kind_owner=facts(tree%root)%kind_owner
                                end if
                            end if
                        end if
                        f%category=whole
                        f%rank=0
                        f%index_token=t
                    end associate
                end do
                table%count=needed
                cycle
            end if
            if (alias/=0) then
                table%names(needed)=association_name(alias,s,st(s)%closing)
                table%count=needed
                cycle
            end if
            do k=1,regions%count
                associate(r=>regions%items(k))
                    if (r%associate_name==0) cycle
                    n=n+1
                    table%names(n)=association_name(r%associate_name,s,st(s)%closing)
                    call read_expression(v,r%tokens,tree)
                    if (tree%root==0) cycle
                    call infer_types(v,tree,st,st(s)%scope,names,facts,table,lookup)
                    table%values(n)=facts(tree%root)
                end associate
            end do
            table%count=needed
        end do
    end subroutine

    function specification(v,names,spec,owner) result(f)
        type(semantic_source), intent(in) :: v
        type(local_names), intent(in) :: names
        type(type_specification), intent(in) :: spec
        integer, intent(in) :: owner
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
            f%kind=selector(v,v%lo(k),v%hi(k))
            f%kind_owner=names%kind_origin(v,owner,f%kind)
        end if
    end function

    subroutine infer_types(v,tree,st,scope,names,facts,aliases,lookup,bindings,access)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        type(statement), intent(in) :: st(0:)
        integer, intent(in) :: scope
        type(local_names), intent(in) :: names
        type(type_fact), allocatable, intent(inout) :: facts(:)
        type(association_table), optional, intent(in) :: aliases
        type(project_lookup), optional, intent(inout) :: lookup
        ! Refine the caller's reference bindings for this tree only. Never
        ! propagate them with a result through a group, operator or alias.
        type(reference_binding), allocatable, optional, intent(inout) :: bindings(:)
        logical, optional, intent(in) :: access
        logical :: track
        integer :: i,p,nested,controls(max_depth)

        if (tree%root==0) return
        track=.false.
        if (present(access)) track=access.and.present(bindings)
        if (allocated(facts)) then
            if (size(facts)<tree%count) deallocate(facts)
        end if
        if (.not.allocated(facts)) allocate(facts(max(16,2*tree%count)))
        facts(:tree%count)=type_fact()
        if (present(bindings)) then
            if (allocated(bindings)) then
                if (size(bindings)<tree%count) deallocate(bindings)
            end if
            if (.not.allocated(bindings)) allocate(bindings(size(facts)))
            bindings(:tree%count)=reference_binding()
            bindings(:tree%count)%kind=tree%nodes(:tree%count)%binding
        end if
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
        function declared(ref) result(f)
            type(entity_ref), intent(in) :: ref
            type(type_fact) :: f
            type(entity_ref) :: def
            type(declaration_facts) :: info
            if (ref%statement==0) return
            info=facts_for(v,st,ref)
            f=specification(v,names,info%spec,ref%scope)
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
            type(lexical_form) :: form
            call describe_atom(v%text,v%lo,v%hi,t,last,form)
            if (form%constraint/=0) return
            select case(form%rule)
            case (logical_rule)
                f=type_fact(boolean,0,kind='default')
            case (binary_rule,octal_rule,hex_rule)
                ! BOZ literals have no intrinsic category, but conversions
                ! of these bit strings are scalar.
                f%rank=0
                return
            case (character_rule)
                f=type_fact(string_type,0,kind='default')
            case (integer_rule)
                f=type_fact(whole,0,kind='default')
            case (real_rule)
                f=type_fact(floating,0,kind='default')
                if (form%extension) f%kind=''
                if (form%exponent_letter%token/=0) then
                    if (index('Dd',v%text(v%lo(t)+form%exponent_letter%first))/=0) f%kind='double'
                end if
            case default
                return
            end select
            associate(k=>form%kind_param)
                if (k%token==0) return
                f%kind=selector(v,v%lo(k%token)+k%first-1,v%lo(k%token)+k%last)
                f%kind_owner=names%kind_origin(v,scope,f%kind)
            end associate
        end function

        subroutine append_part(chain,part)
            integer, intent(in) :: chain,part
            integer :: rank
            ! R915/R916 have component syntax. Only interpret these
            ! spellings after establishing an intrinsic parent type.
            if (tree%nodes(chain)%child/=part.and.tree%nodes(part)%kind==name_node.and. &
                facts(chain)%category/=unknown.and.facts(chain)%category/=derived) then
                select case(spelling(v%text,v%lo,v%hi,tree%nodes(part)%token))
                case ('re','im')
                    if (facts(chain)%category==cmplx_type) then
                        facts(chain)%category=floating
                        facts(part)=facts(chain)
                        if (present(bindings)) bindings(part)%kind=complex_part_binding
                        return
                    end if
                case ('kind','len')
                    if (facts(chain)%category==string_type.or. &
                        spelling(v%text,v%lo,v%hi,tree%nodes(part)%token)=='kind') then
                        facts(chain)=type_fact(whole,0)
                        facts(part)=facts(chain)
                        if (present(bindings)) bindings(part)%kind=type_parameter_binding
                        return
                    end if
                end select
            end if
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
                facts(j)=specification(v,names,read_specification(v,tree%nodes(j)%first,t-2),scope)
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

        function visible_name(t,part) result(f)
            integer, intent(in) :: t
            integer, optional, intent(in) :: part
            type(type_fact) :: f
            type(entity_ref) :: ref
            type(linked_type) :: info
            integer :: k,opening,owner,slot
            ref=names%find(v%text,v%lo,v%hi,v%hash,t,scope,.true.)
            opening=0
            if (present(lookup).and.(ref%scope/=scope.or.ref%statement==0)) &
                call lookup%imported_object(v,scope,t,opening,owner,info,slot)
            if (present(aliases)) then
                if (aliases%count>0) then
                    k=association_at(v,t,scope,names,aliases%names(:aliases%count))
                    if (k/=0) then
                        if (opening>aliases%names(k)%opening.and.opening<aliases%names(k)%closing) k=0
                    end if
                    if (k/=0) then
                        f=aliases%values(k)
                        if (.not.aliases%names(k)%concurrent_index) then
                            f%index_token=0
                            f%associate_token=aliases%names(k)%token
                        end if
                        return
                    end if
                end if
            end if
            if (opening==0) then
                f=declared(ref)
                if (present(part).and.track) then
                    call bind_local(part,ref)
                    if (f%rank>0) bindings(part)%kind=data_binding
                end if
                return
            end if
            ! Even an unresolved explicit import hides a host declaration.
            if (owner==0) return
            if (present(bindings).and.present(part)) then
                bindings(part)%kind=data_binding
                bindings(part)%object_owner=owner
                bindings(part)%object_slot=slot
            end if
            f=linked_fact(info,owner)
        end function

        subroutine bind_local(part,ref)
            integer, intent(in) :: part
            type(entity_ref), intent(in) :: ref
            if (.not.present(bindings).or.ref%statement==0) return
            associate(b=>bindings(part))
                b%declaration_token=ref%name
                if (present(lookup)) call lookup%local_object(v,ref%scope,ref%statement,ref%name,b%object_owner,b%object_slot)
            end associate
        end subroutine

        function linked_fact(info,owner) result(f)
            type(linked_type), intent(in) :: info
            integer, intent(in) :: owner
            type(type_fact) :: f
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
            type(entity_ref) :: ref
            logical :: found
            integer :: parent,part,t,j,slot,component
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
            component=part
            if (parent/=0) then
                if (tree%nodes(parent)%kind==coindexed_node) then
                    component=parent
                    parent=tree%nodes(component)%parent
                end if
            end if
            if (parent/=0) then
                if (tree%nodes(parent)%kind==component_node.and.tree%nodes(parent)%child/=component) then
                    if (facts(parent)%definition/=0) then
                        ref=names%find(v%text,v%lo,v%hi,v%hash,t,facts(parent)%definition,.false.)
                        f=declared(ref)
                        if (track) then
                            call bind_local(part,ref)
                            if (.not.ref%callable.and.ref%statement/=0) bindings(part)%kind=data_binding
                        end if
                    else if (facts(parent)%project_definition/=0.and.present(lookup)) then
                        call lookup%component(v,scope,facts(parent)%project_definition,t,info,found,slot)
                        if (found) then
                            if (present(bindings)) then
                                bindings(part)%kind=data_binding
                                bindings(part)%object_owner=facts(parent)%project_definition
                                bindings(part)%object_slot=slot
                            end if
                            f=linked_fact(info,facts(parent)%project_definition)
                        end if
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
            f=visible_name(t,part)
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

        ! Ordinary functions return the declared rank independently of
        ! the actual arguments. For an elemental function the scalar
        ! result is applied at each element of conformable arrays.
        integer function elemental_rank(base) result(rank)
            integer, intent(in) :: base
            integer :: j,r
            rank=0
            j=tree%nodes(base)%next
            do while(j/=0)
                r=facts(j)%rank
                if (r>0) then
                    if (rank>0.and.rank/=r) then
                        rank=-1
                        return
                    end if
                    rank=r
                else if (r<0.and.rank==0) then
                    rank=-1
                end if
                j=tree%nodes(j)%next
            end do
        end function

        logical function function_call(id,base,f) result(found)
            integer, intent(in) :: id,base
            type(type_fact), intent(out) :: f
            type(entity_ref) :: ref
            type(linked_type) :: info
            type(reference_binding) :: binding
            integer :: t,p
            logical :: elemental
            found=.false.
            if (tree%nodes(base)%kind/=name_node.or.facts(base)%category/=unknown) return
            if (facts(base)%associate_token/=0.or.facts(base)%index_token/=0) return
            p=tree%nodes(id)%parent
            if (p/=0) then
                if (tree%nodes(p)%kind==component_node.and.tree%nodes(p)%child/=id) return
            end if
            t=tree%nodes(base)%token
            if (present(lookup)) then
                call lookup%function_result(v,scope,t,binding%project_function,elemental,info)
                if (binding%project_function==0) return
                f=linked_fact(info,binding%project_function)
            else
                ref=names%local_function(v,st,t,scope,binding%local_function,elemental)
                if (binding%local_function==0) return
                f=declared(ref)
            end if
            binding%kind=procedure_binding
            if (present(bindings)) bindings(id)=binding
            if (elemental.and.f%rank==0) f%rank=elemental_rank(base)
            found=.true.
        end function

        function selected(base) result(f)
            integer, intent(in) :: base
            type(type_fact) :: f
            integer :: j,count,rank
            f=facts(base)
            j=tree%nodes(base)%next
            if (f%category==string_type.and.j/=0) then
                if (tree%nodes(j)%kind==triplet_node.and.tree%nodes(j)%next==0) then
                    ! A substring following a section retains the section's rank.
                    if (f%rank==0.or.tree%nodes(base)%kind/=name_node) return
                end if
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
            character(16) :: generic
            associate(node=>tree%nodes(id),f=>facts(id))
                a=node%child
                select case(node%kind)
                case (name_node)
                    f=name_type(id)
                case (literal_node)
                    f=literal(node%first,node%last)
                case (group_node,keyword_node,coindexed_node)
                    f=facts(a)
                case (positive,negative)
                    if (facts(a)%category<=cmplx_type) f=facts(a)
                case (logical_not)
                    if (facts(a)%category==boolean) f=facts(a)
                case (reference_node)
                    if (node%parent/=0) then
                        if (tree%nodes(node%parent)%kind==coindexed_node) then
                            f=selected(a)
                            return
                        end if
                    end if
                    generic=resolve_intrinsic(v,tree,st,scope,names,facts(a),lookup,id)
                    if (generic/='') then
                        if (present(bindings)) bindings(id)%kind=intrinsic_binding
                        facts(a)=type_fact()
                        f=intrinsic_result(generic,v,tree,scope,names,facts,a)
                    else if (.not.function_call(id,a,f)) then
                        f=selected(a)
                    end if
                case (conditional_node)
                    f=alternatives(a)
                case (array_node,implied_do_node)
                    f=sequence(a)
                    ! An implied DO contributes values, not an array expression.
                    if (node%kind==implied_do_node) f%rank=-1
                case (type_spec_node)
                    f=specification(v,names,read_specification(v,node%first,node%last),scope)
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
