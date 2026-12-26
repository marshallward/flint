! Optional facts indexed by expression node. The syntax tree stays reusable
! even when a declaration or the meaning of an operator is unknown.
module expression_types
    use array_values, only: constant_vector
    use intrinsic_catalog, only: reshape_result,numeric_reduction,ordered_reduction
    use array_values, only: array_info,resolved_facts,unknown_bound,integer_intrinsic,array_inquiry
    use array_specs, only: literal_bound
    use intrinsic_catalog, only: extremum,absolute_value,arithmetic_pair,array_size,bound_result
    use intrinsic_catalog, only: elemental_function
    use argument_checks, only: constructor_size
    use flint_lexical, only: literal_length
    use intrinsic_catalog, only: ieee_procedure
    use kind_queries, only: kind_query, inquiry, read_query
    use intrinsic_modules, only: parameter_id
    use intrinsic_catalog, only: select_int_check, select_real_check, select_logical_check, select_char_check
    use intrinsic_arguments, only: matched
    use procedure_interfaces, only: procedure_interface
    use procedure_checks, only: check_specific, applicable
    use type_facts, only: arguments_invalid
    use flint_statements, only: stmt_function
    use flint_lexical, only: lexical_form, describe_atom, integer_rule, real_rule, character_rule, logical_rule, &
                             binary_rule, octal_rule, hex_rule
    use expressions, only: expression_tree, read_expression, max_depth, name_node, literal_node, group_node, &
        reference_node, component_node, keyword_node, array_node, complex_node, implied_do_node, control_node, &
        type_spec_node, conditional_node, coindexed_node, positive, negative, logical_not, power, multiply, divide, &
        add, subtract, concat, eq, ne, lt, le, gt, ge, logical_and, logical_or, equivalent, inequivalent
    use type_facts, only: type_fact, reference_binding, selector
    use type_facts, only: kind_default, kind_double, kind_unknown, arguments_valid
    use declared_types, only: is_constant, is_assumed_type, is_unlimited, is_assumed_size, is_assumed_rank, &
                             is_dummy, is_optional, is_polymorphic, is_pointer, is_procedure
    use control_syntax, only: control_header, read_control
    use expression_results, only: sequence_result, conditional_result, elemental_rank, section_result, &
                                 binary_result, complex_result
    use intrinsic_catalog, only: intrinsic_id, procedures, forms, no_check, kind_check
    use intrinsic_arguments, only: argument_map, match_arguments
    use intrinsic_checks, only: check_intrinsic
    use argument_checks, only: argument_check, literal_axis
    use intrinsic_types, only: intrinsic_result
    use symbols, only: data_binding, intrinsic_binding, procedure_binding
    use symbols, only: complex_part_binding, type_parameter_binding
    use expression_bindings, only: association_name, association_at, collect_association_names
    use semantic_views, only: semantic_source
    use project, only: project_lookup, linked_type, parameter_type
    use declarations, only: spelling, span
    use syntax, only: statement
    use symbols, only: local_names, entity_ref, same_name, declaration_facts, &
                       type_specification, read_specification, unknown, whole, floating, cmplx_type, boolean, string_type, derived
    use bulk_scanner, only: lower
    implicit none
    private
    public :: type_fact, reference_binding, infer_types, type_label
    public :: choose_specific, visible_intrinsic
    public :: association_table, collect_associations
    public :: unknown, whole, floating, cmplx_type, boolean, string_type, derived
    character(10), parameter :: type_label(0:6)=[character(10):: &
        'unknown','integer','real','complex','logical','character','derived']

    type association_table
        type(association_name), allocatable :: names(:)
        type(type_fact), allocatable :: values(:)
        type(span), allocatable :: sources(:)
        integer :: count=0
    end type
contains
    ! A module rename can hide a generic intrinsic even when the local
    ! spelling is itself in the catalog. Bind and Effects need the same id.
    integer function visible_intrinsic(v,st,scope,names,t,lookup) result(id)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:)
        integer, intent(in) :: scope,t
        type(local_names), intent(in) :: names
        type(project_lookup), optional, intent(inout) :: lookup
        integer :: candidate,opening
        character(63) :: key
        id=0
        key=selector(v,v%lo(t),v%hi(t))
        candidate=intrinsic_id(key,modeled_only=.true.)
        if (candidate/=0) then
            if (procedures(candidate)%family==ieee_procedure) candidate=0
        end if
        if (candidate==0.or..not.names%allows_intrinsic(v,st,t,scope,present(lookup))) then
            if (present(lookup)) then
                id=lookup%imported_intrinsic(v,scope,trim(key))
            else
                id=names%module_parameter(v,st,t,scope,opening,procedure_only=.true.)
            end if
            return
        end if
        if (present(lookup)) then
            if (.not.lookup%allows_intrinsic(v,scope,trim(procedures(candidate)%name))) return
        end if
        id=candidate
    end function

    ! A missing interface can still compete. Prefer a nonelemental
    ! specific over an elemental fallback, never declaration order.
    integer function choose_specific(v,tree,base,facts,names,lookup,candidates) result(target)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: base,candidates(:)
        type(type_fact), intent(in) :: facts(:)
        type(local_names), target, intent(in) :: names
        type(project_lookup), optional, intent(inout) :: lookup
        type(procedure_interface), pointer :: sig
        type(argument_check) :: match
        integer :: i,level,possible(2),selected(2)
        target=0
        possible=0
        selected=0
        do i=1,size(candidates)
            if (present(lookup)) then
                sig=>lookup%signature(candidates(i))
            else
                sig=>names%signature(candidates(i))
            end if
            if (.not.associated(sig)) return
            if (.not.allocated(sig%dummy)) return
            match=applicable(sig,v,tree,base,facts,candidates(i),names%processor,lookup)
            if (match%status==arguments_invalid) cycle
            level=merge(2,1,sig%elemental)
            possible(level)=possible(level)+1
            if (match%status==arguments_valid) selected(level)=candidates(i)
        end do
        level=merge(1,2,possible(1)>0)
        if (possible(level)==1) target=selected(level)
    end function

    ! Publish one header at a time. Selectors and inherited index kinds
    ! see enclosing associations, never a sibling from the same header.
    subroutine collect_associations(v, st, names, table, lookup)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:)
        type(local_names), intent(in) :: names
        type(association_table), intent(out) :: table
        type(project_lookup), optional, intent(inout) :: lookup
        type(span), allocatable :: sources(:)
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        type(type_fact) :: selector_value
        type(reference_binding) :: selector_binding(1)
        integer :: total, k, opening, scope

        call collect_association_names(v, st, table%names, total, sources)
        if (total == 0) return
        allocate(table%values(total))
        k = 1
        do while (k <= total)
            opening = table%names(k)%opening
            scope = st(opening)%scope
            if (table%names(k)%guard/=0) then
                ! Infer the selector once outside all guards.
                selector_value=type_fact()
                selector_binding=reference_binding()
                call read_expression(v,sources(k),tree)
                if (tree%root/=0.and.tree%count==1) then
                    call infer_types(v,tree,st,scope,names,facts,table,lookup,selector_binding)
                    selector_value=facts(tree%root)
                else if (tree%root/=0) then
                    call infer_types(v,tree,st,scope,names,facts,table,lookup)
                    selector_value=facts(tree%root)
                end if
            end if
            do while (k <= total)
                if (table%names(k)%opening /= opening) exit
                if (table%names(k)%concurrent_index) then
                    table%values(k) = index_fact(table%names(k)%token, sources(k))
                else if (table%names(k)%guard/=0) then
                    call guarded_fact(k,table%names(k)%guard)
                else if (sources(k)%first /= 0) then
                    table%values(k) = selector_fact(sources(k))
                end if
                k = k + 1
            end do
            table%count = k - 1
        end do
        ! Effects can follow a selector in its original scope. Binding-only
        ! builds still collect just the association names.
        call move_alloc(sources,table%sources)
    contains
        ! 11.1.10.3: retain the selector's type and kind. RANK DEFAULT
        ! keeps the original attributes; RANK(*) is rank-one assumed-size.
        subroutine guarded_fact(slot,guard)
            integer, intent(in) :: slot,guard
            type(control_header) :: h
            integer :: rank,t
            type(entity_ref) :: def
            table%values(slot)=selector_value
            associate(flags=>table%names(slot)%attributes,f=>table%values(slot))
                flags=selector_binding(1)%attributes
                h=read_control(v,st(guard)%kind,st(guard)%code,v%stmt(guard+1))
                if (.not.h%complete.or.h%contents%first==0) return
                if (h%rule==1156) then
                    t=h%contents%first
                    f=specification(v,names,read_specification(v,t,h%contents%last),scope)
                    f%rank=selector_value%rank
                    flags=iand(flags,not(ior(is_unlimited,ior(is_optional,is_dummy))))
                    if (spelling(v%text,v%lo,v%hi,st(guard)%code)=='type') flags=iand(flags,not(is_polymorphic))
                    if (f%category/=unknown.or.v%hash(t)==0) return
                    f%category=derived
                    f%type_name=t
                    def=names%find(v%text,v%lo,v%hi,v%hash,t,scope,.true.,derived=.true.)
                    f%definition=def%statement
                    if (present(lookup)) f%project_definition=lookup%guard_definition(v,scope,selector(v,v%lo(t),v%hi(t)))
                    return
                end if
                flags=iand(flags,not(ior(is_assumed_rank,ior(is_optional,is_dummy))))
                f%rank=-1
                if (spelling(v%text,v%lo,v%hi,h%contents%first)=='*') then
                    flags=ior(flags,is_assumed_size)
                    f%rank=1
                    return
                end if
                call read_expression(v,h%contents,tree)
                if (tree%root==0) return
                if (literal_axis(v,tree,tree%root,rank)) then
                    if (rank>=0.and.rank<=15) f%rank=rank
                end if
            end associate
        end subroutine

        function selector_fact(tokens) result(f)
            type(span), intent(in) :: tokens
            type(type_fact) :: f

            call read_expression(v, tokens, tree)
            if (tree%root == 0) return
            call infer_types(v, tree, st, scope, names, facts, table, lookup)
            f = facts(tree%root)
        end function selector_fact

        function index_fact(token, spec) result(f)
            integer, intent(in) :: token
            type(span), intent(in) :: spec
            type(type_fact) :: f, outer

            if (spec%first /= 0) then
                f = specification(v, names, read_specification(v, spec%first, spec%last), scope)
            else
                ! 19.4: inherit only integer kind from the enclosing name.
                outer = selector_fact(span(token, token))
                if (outer%category == whole) then
                    call f%copy_kind(outer)
                end if
            end if
            f%category = whole
            f%rank = 0
            f%index_token = token
        end function index_fact
    end subroutine collect_associations

    function specification(v,names,spec,owner) result(f)
        type(semantic_source), intent(in) :: v
        type(local_names), intent(in) :: names
        type(type_specification), intent(in) :: spec
        integer, intent(in) :: owner
        type(type_fact) :: f
        integer :: k
        character(63) :: key
        f%category=spec%category
        f%storage_bytes=spec%storage_bytes
        f%char_length=spec%char_length
        f%type_name=spec%type_name
        k=spec%selector%first
        if (spec%double_precision) then
            call f%set_kind(kind_double)
        else if (spec%default_kind) then
            call f%set_kind(kind_default)
        else if (k/=0.and.k==spec%selector%last) then
            key=selector(v,v%lo(k),v%hi(k))
            call f%set_selector(key,names%kind_origin(v,owner,key))
        end if
    end function

    subroutine infer_types(v,tree,st,scope,names,facts,aliases,lookup,bindings,access,arguments_only,dummy_slots)
        integer, optional, intent(inout) :: dummy_slots(:)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        type(statement), intent(in) :: st(0:)
        integer, intent(in) :: scope
        type(local_names), target, intent(in) :: names
        type(type_fact), allocatable, intent(inout) :: facts(:)
        type(association_table), optional, intent(in) :: aliases
        type(project_lookup), optional, intent(inout) :: lookup
        ! Refine the caller's reference bindings for this tree only. Never
        ! propagate them with a result through a group, operator or alias.
        type(reference_binding), optional, intent(inout) :: bindings(:)
        logical, optional, intent(in) :: access,arguments_only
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
                if (i==tree%root.and.present(arguments_only)) then
                    if (arguments_only) return
                end if
                call evaluate(i)
                associate(f=>facts(i))
                    if (f%kind_value==0.and.(f%kind_form/=kind_unknown.or.f%storage_bytes>0)) then
                        call f%resolve_kind(names%processor)
                        if (f%kind_owner/=0.and.f%kind_value==0) then
                            if (present(lookup)) then
                                call lookup%resolve_selector(v,names%processor,f)
                            else
                                call names%resolve_selector(v,st,f)
                            end if
                        end if
                    end if
                end associate
                p=tree%nodes(i)%parent
                if (p==0) return
                if (tree%nodes(p)%kind==component_node) call append_part(p,i)
                if (tree%nodes(i)%next/=0) exit
                i=p
            end do
            i=tree%nodes(i)%next
        end do
    contains
        function declared(ref,part) result(f)
            type(array_info) :: bounds
            type(entity_ref), intent(in) :: ref
            integer, optional, intent(in) :: part
            type(type_fact) :: f
            type(entity_ref) :: def
            type(declaration_facts) :: info
            type(kind_query) :: q
            if (ref%statement==0) return
            call resolved_facts(v,st,names,ref,info,bounds,lookup)
            if (present(part).and.present(bindings)) then
                bindings(part)%attributes=info%attributes
                bindings(part)%declared_shape=info%shape
                bindings(part)%upper_vector=info%upper_vector
                bindings(part)%lower_vector=info%lower_vector
            end if
            f=specification(v,names,info%spec,ref%scope)
            if (info%spec%selector%last>info%spec%selector%first) then
                q=read_query(v,info%spec%selector)
                if (present(lookup)) then
                    f%kind_value=lookup%local_query(v,names%processor,ref%scope,q)
                else
                    f%kind_value=names%query_value(v,st,ref%scope,q,0)
                end if
            end if
            if (f%category==unknown.and.iand(info%attributes,ior(is_assumed_type,is_unlimited))==0) return
            f%rank=info%rank
            f%corank=bounds%corank
            if (info%rank>0) then
                f%extent=bounds%extent
                f%lower=bounds%lower
            else if (info%rank==0.and.bounds%count==0) then
                f%integer_value=bounds%value(1)
            else if (info%rank==0.and.f%category==whole.and..not.ref%unstable.and..not.ref%callable) then
                f%relative_to=ref%name
            end if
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
            character(63) :: key
            call describe_atom(v%text,v%lo,v%hi,t,last,form)
            if (form%constraint/=0) return
            select case(form%rule)
            case (logical_rule)
                f=type_fact(boolean,0)
                call f%set_kind(kind_default)
            case (binary_rule,octal_rule,hex_rule)
                ! BOZ literals have no intrinsic category, but conversions
                ! of these bit strings are scalar.
                f%rank=0
                return
            case (character_rule)
                f=type_fact(string_type,0)
                f%char_length=literal_length(v%text,v%lo,form,.false.)
                call f%set_kind(kind_default)
            case (integer_rule)
                f=type_fact(whole,0)
                if (.not.literal_bound(v,span(t,last),f%integer_value)) f%integer_value=unknown_bound
                call f%set_kind(kind_default)
            case (real_rule)
                f=type_fact(floating,0)
                call f%set_kind(kind_default)
                if (form%extension) call f%set_kind(kind_unknown)
                if (form%exponent_letter%token/=0) then
                    if (index('Dd',v%text(v%lo(t)+form%exponent_letter%first))/=0) call f%set_kind(kind_double)
                end if
            case default
                return
            end select
            associate(k=>form%kind_param)
                if (k%token==0) return
                key=selector(v,v%lo(k%token)+k%first-1,v%lo(k%token)+k%last)
                call f%set_selector(key,names%kind_origin(v,scope,key))
            end associate
        end function

        subroutine append_part(chain,part)
            integer, intent(in) :: chain,part
            integer :: rank,extent(15)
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
            if (rank>0) extent=facts(chain)%extent
            facts(chain)=facts(part)
            if (tree%nodes(chain)%child==part) return
            if (present(bindings)) then
                bindings(chain)%attributes=0
                if (rank==0.and.tree%nodes(part)%kind==name_node) bindings(chain)%attributes=bindings(part)%attributes
            end if
            if (rank<0.or.(rank>0.and.facts(part)%rank/=0)) then
                facts(chain)%rank=-1
            else if (rank>0) then
                facts(chain)%rank=rank
                facts(chain)%extent=extent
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
                    call facts(j)%copy_kind(outer)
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
            if (ref%scope/=scope.or.ref%statement==0) then
                if (present(lookup)) then
                    call lookup%imported_object(v,scope,t,opening,owner,info,slot)
                else
                    owner=0
                    slot=names%module_parameter(v,st,t,scope,opening)
                    info=parameter_type(slot)
                end if
            end if
            if (present(aliases)) then
                if (aliases%count>0) then
                    k=association_at(v,t,scope,names,aliases%names(:aliases%count))
                    if (k/=0) then
                        if (opening>aliases%names(k)%opening.and.opening<aliases%names(k)%closing) k=0
                    end if
                    if (k/=0) then
                        f=aliases%values(k)
                        if (present(bindings).and.present(part)) bindings(part)%attributes=aliases%names(k)%attributes
                        if (.not.aliases%names(k)%concurrent_index) then
                            f%index_token=0
                            f%associate_token=aliases%names(k)%token
                        end if
                        return
                    end if
                end if
            end if
            if (opening==0) then
                f=declared(ref,part)
                if (present(part).and.track) then
                    call bind_local(part,ref)
                    if (f%rank>0) bindings(part)%kind=data_binding
                end if
                return
            end if
            ! Even an unresolved explicit import hides a host declaration.
            if (owner==0.and.info%category==unknown) return
            if (present(bindings).and.present(part)) then
                bindings(part)%kind=data_binding
                bindings(part)%object_owner=owner
                bindings(part)%object_slot=slot
                bindings(part)%attributes=info%attributes
                bindings(part)%use_associated=info%use_associated
            end if
            f=linked_fact(info,owner)
            if (owner==0.and.f%category==string_type) &
                f%kind_value=names%processor%parameter_value(parameter_id('iso_c_binding','c_char'))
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
            f%storage_bytes=info%storage_bytes
            f%char_length=info%char_length
            f%rank=info%rank
            f%corank=info%bounds%corank
            f%extent=info%bounds%extent
            f%lower=info%bounds%lower
            if (info%bounds%count==0) f%integer_value=info%bounds%value(1)
            f%project_definition=info%definition
            if (present(lookup).and.info%query%id/=0) f%kind_value=lookup%query_value(names%processor,owner,info%query,0)
            if (info%default_kind) call f%set_kind(kind_default)
            if (info%double_precision) call f%set_kind(kind_double)
            if (allocated(info%selector)) then
                if (len(info%selector)>0.and.len(info%selector)<=len(f%kind).and.index(info%selector,' ')==0) then
                    call f%set_selector(lower(info%selector),merge(owner,0,index('0123456789',info%selector(:1))==0))
                end if
            end if
        end function

        function name_type(id) result(f)
            integer, intent(in) :: id
            type(type_fact) :: f
            type(linked_type) :: info
            type(entity_ref) :: ref
            logical :: found
            integer :: parent,part,t,j,slot
            t=tree%nodes(id)%token
            parent=tree%nodes(id)%parent
            if (parent/=0) then
                if (tree%nodes(parent)%kind==type_spec_node) return
            end if
            part=tree%binding_part(id)
            parent=tree%component_parent(part)
            if (parent/=0) then
                if (facts(parent)%definition/=0) then
                    ref=names%find(v%text,v%lo,v%hi,v%hash,t,facts(parent)%definition,.false.)
                    f=declared(ref,part)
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
                            bindings(part)%attributes=info%attributes
                        end if
                        f=linked_fact(info,facts(parent)%project_definition)
                    end if
                end if
                return
            end if
            do j=nested,1,-1
                if (same_name(v%text,v%lo,v%hi,v%hash,t,facts(controls(j))%index_token)) then
                    f=facts(controls(j))
                    return
                end if
            end do
            f=visible_name(t,part)
        end function

        ! Resolve a bare procedure designator once. Components, aliases
        ! and implied DO indices cannot fall through to same-named functions.
        logical function function_call(id,base,f) result(found)
            integer, intent(in) :: id,base
            type(type_fact), intent(out) :: f
            type(entity_ref) :: ref
            type(linked_type) :: info
            type(reference_binding) :: binding
            type(procedure_interface), pointer :: sig
            type(argument_check) :: checked
            integer :: t,generic
            integer, allocatable :: candidates(:)
            logical :: elemental
            found=.false.
            if (tree%nodes(base)%kind/=name_node) return
            if (facts(base)%associate_token/=0.or.facts(base)%index_token/=0) return
            if (tree%component_parent(id)/=0) return
            t=tree%nodes(base)%token
            generic=visible_intrinsic(v,st,scope,names,t,lookup)
            if (generic/=0) then
                if (present(bindings)) bindings(id)%kind=intrinsic_binding
                facts(base)=type_fact()
                f=intrinsic_call(generic,base,id)
                found=.true.
                return
            end if
            if (facts(base)%category/=unknown) then
                ! A scalar result declaration plus a procedure binding
                ! (e.g. LOGICAL LSAME; EXTERNAL LSAME) supplies rank too.
                ! A type declaration alone cannot distinguish a call.
                if (present(bindings)) then
                    if (bindings(id)%kind==procedure_binding.and.facts(base)%rank==0) then
                        f=facts(base)
                        found=.true.
                    end if
                end if
                return
            end if
            if (present(lookup)) then
                binding%project_function=lookup%specific_procedure(v,scope,t,stmt_function,candidates)
                if (allocated(candidates)) binding%project_function=choose_specific(v,tree,base,facts,names,lookup,candidates)
                if (binding%project_function==0) return
                call lookup%specific_result(binding%project_function,elemental,info)
                f=linked_fact(info,binding%project_function)
                binding%attributes=iand(info%attributes,ior(is_procedure,is_pointer))
            else
                binding%local_function=names%local_specific(v,st,t,scope,stmt_function,candidates)
                if (allocated(candidates)) binding%local_function=choose_specific(v,tree,base,facts,names,lookup,candidates)
                if (binding%local_function==0) return
                ref=names%specific_result(v,st,binding%local_function,elemental)
                f=declared(ref)
                binding%attributes=iand(ref%attributes,ior(is_procedure,is_pointer))
            end if
            binding%kind=procedure_binding
            if (present(bindings)) then
                if (present(lookup)) then
                    sig=>lookup%signature(binding%project_function)
                else
                    sig=>names%signature(binding%local_function)
                end if
                if (associated(sig)) then
                    if (allocated(sig%dummy)) then
                        call check_specific(sig,v,tree,base,facts,bindings,checked,binding%project_function, &
                                            names%processor,lookup,dummy_slots,integer_value=f%integer_value)
                        binding%argument_status=checked%status
                        binding%argument_reason=checked%reason
                    end if
                end if
                bindings(id)=binding
            end if
            if (elemental.and.f%rank==0) then
                f%rank=elemental_rank(tree,facts,base)
                call elemental_shape(f,base)
            end if
            found=.true.
        end function

        subroutine elemental_shape(f,base)
            type(type_fact), intent(inout) :: f
            integer, intent(in) :: base
            integer :: j,n
            logical :: first
            n=f%rank
            if (n<1.or.n>15) return
            first=.true.
            j=tree%nodes(base)%next
            do while(j/=0)
                if (facts(j)%rank==n) then
                    if (first) then
                        f%extent=facts(j)%extent
                        first=.false.
                    else
                        if (any(f%extent>=0.and.facts(j)%extent>=0.and.f%extent/=facts(j)%extent)) f%shape_conflict=.true.
                        where(facts(j)%extent<0) f%extent=-1
                    end if
                end if
                j=tree%nodes(j)%next
            end do
        end subroutine

        function intrinsic_call(id,base,call_node) result(f)
            integer, intent(in) :: id,base,call_node
            integer :: values(16),n,j
            type(type_fact) :: f
            type(argument_map) :: args
            type(array_info) :: vector
            type(argument_check) :: checked
            type(kind_query) :: q
            associate(proc=>procedures(id))
                call match_arguments(forms(proc%form),v,tree,base,args,facts)
                if (proc%rule==reshape_result.and.args%status==matched) then
                    j=args%value(2)
                    if (facts(j)%rank==1.and.facts(j)%category==whole.and.vector_scope()) &
                        call constant_vector(v,st,names,scope,tree,j,vector,lookup)
                end if
                if (present(bindings).and.proc%check/=no_check) then
                    checked=check_intrinsic(proc%check,args,v,tree,facts,bindings,base,names%processor,vector)
                    bindings(call_node)%argument_status=checked%status
                    bindings(call_node)%argument_reason=checked%reason
                    ! 10.1.12: the kind of a typed variable or literal is
                    ! fixed without evaluating its value or the target kind.
                    if (proc%check==kind_check.and.checked%status==arguments_valid) then
                        select case(tree%nodes(args%value(1))%kind)
                        case(name_node,literal_node)
                            bindings(call_node)%attributes=is_constant
                        end select
                    end if
                end if
                f=intrinsic_result(proc%rule,args,v,tree,scope,names,facts,base,bindings)
                if (args%status/=matched) return
                if (proc%rule==reshape_result.and.vector%rank==1.and.vector%count>0) then
                    n=vector%count
                    if (all(vector%value(:n)>=0)) then
                        f%rank=n
                        f%extent(:n)=vector%value(:n)
                    end if
                end if
                if (elemental_function(proc)) call elemental_shape(f,base)
                if (f%rank==0.and.f%category==whole) then
                    select case(proc%rule)
                    case(numeric_reduction,ordered_reduction)
                        if (vector_scope().and.facts(args%value(1))%rank==1) then
                            call constant_vector(v,st,names,scope,tree,call_node,vector,lookup)
                            if (vector%rank==0) f%integer_value=vector%value(1)
                        end if
                    case(array_size,bound_result)
                        j=0
                        if (args%value(2)/=0) then
                            j=facts(args%value(2))%integer_value
                            if (j<1) return
                        end if
                        associate(arg=>facts(args%value(1)))
                            f%integer_value=array_inquiry(proc%name,arg%rank,arg%lower,arg%extent,j)
                        end associate
                    case(absolute_value,arithmetic_pair,extremum)
                        if (proc%rule==extremum) then
                            j=tree%nodes(base)%next
                            n=0
                            do while(j/=0)
                                if (n==size(values)) return
                                n=n+1
                                values(n)=facts(j)%integer_value
                                j=tree%nodes(j)%next
                            end do
                        else
                            n=merge(1,2,proc%rule==absolute_value)
                            if (any(args%value(:n)==0)) return
                            values(:n)=facts(args%value(:n))%integer_value
                        end if
                        f%integer_value=integer_intrinsic(id,values(:n))
                    end select
                end if
                select case(proc%check)
                case(kind_check)
                    f%inquiry_value=facts(args%value(1))%kind_value
                case(select_int_check,select_real_check,select_logical_check,select_char_check)
                    q=inquiry(v,tree,id,args)
                    f%inquiry_value=q%value(names%processor)
                    if (present(bindings).and.q%id/=0.and.checked%status==arguments_valid) &
                        bindings(call_node)%attributes=is_constant
                end select
            end associate
        end function

        ! Reusing the declaration evaluator requires the same lexical
        ! environment. Implied DOs and associations add local identities.
        logical function vector_scope()
            vector_scope=nested==0
            if (present(aliases)) vector_scope=vector_scope.and.aliases%count==0
        end function

        subroutine evaluate(id)
            integer, intent(in) :: id
            integer :: a,b
            type(array_info) :: vector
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
                    if (node%kind==negative.and.f%integer_value/=unknown_bound) f%integer_value=-f%integer_value
                    if (node%kind==negative) f%inquiry_value=0
                    if (node%kind==negative) f%relative_to=0
                case (logical_not)
                    if (facts(a)%category==boolean) f=facts(a)
                case (reference_node)
                    if (node%parent/=0) then
                        if (tree%nodes(node%parent)%kind==coindexed_node) then
                            f=section_result(v,tree,facts,a)
                            return
                        end if
                    end if
                    if (.not.function_call(id,a,f)) then
                        f=section_result(v,tree,facts,a)
                        if (present(bindings).and.f%rank==0.and.f%category==whole.and.facts(a)%rank==1) then
                            if (iand(bindings(id)%attributes,is_constant)/=0.and.vector_scope()) then
                                call constant_vector(v,st,names,scope,tree,id,vector,lookup)
                                if (vector%rank==0) f%integer_value=vector%value(1)
                            end if
                        end if
                    end if
                case (conditional_node)
                    f=conditional_result(v,tree,facts,a)
                case (array_node,implied_do_node)
                    f=sequence_result(v,tree,facts,a)
                    f%extent(1)=constructor_size(tree,facts,id)
                    ! An implied DO contributes values, not an array expression.
                    if (node%kind==implied_do_node) f%rank=-1
                case (type_spec_node)
                    f=specification(v,names,read_specification(v,node%first,node%last),scope)
                case (complex_node)
                    b=tree%nodes(a)%next
                    f=complex_result(facts(a),facts(b))
                case (power,multiply,divide,add,subtract,concat,eq,ne,lt,le,gt,ge, &
                      logical_and,logical_or,equivalent,inequivalent)
                    b=tree%nodes(a)%next
                    f=binary_result(node%kind,facts(a),facts(b),names%processor)
                end select
                if (node%kind/=name_node.and.f%rank>0) f%lower=1
                select case(node%kind)
                case(name_node,add,subtract,group_node,positive,keyword_node)
                case default
                    f%relative_to=0
                end select
                do while(a/=0)
                    f%invalid_section=f%invalid_section.or.facts(a)%invalid_section
                    f%shape_conflict=f%shape_conflict.or.facts(a)%shape_conflict
                    a=tree%nodes(a)%next
                end do
                if (node%kind/=name_node.and.node%kind/=control_node) f%index_token=0
                if (node%kind/=name_node) f%associate_token=0
            end associate
        end subroutine
    end subroutine
end module
