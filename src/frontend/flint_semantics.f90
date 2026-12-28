! Statement numbers and regions refer to the primary file. Tree nodes
! refer to the composed context when project-owned includes participate.
module flint_semantics
    use storage_layouts, only: storage_info,storage_layout,measure_storage,numeric_storage,character_storage
    use attribute_inquiries, only: attribute_info,scope_evidence
    use declarations, only: attr_pointer,attr_private,attr_public,attr_optional,attr_protected,attr_save, &
        attr_external,attr_intrinsic,attr_asynchronous,attr_contiguous,attr_parameter,attr_target,attr_value, &
        attr_volatile,attr_dimension,attr_intent,attr_bind,attr_rank,attr_codimension
    use expression_results, only: section_span
    use array_characteristics, only: array_info,unknown_bound
    use array_values, only: resolved_facts
    use flint_effects, only: effect_workspace, statement_effects
    use flint_processor, only: processor_model, gfortran_model
    use procedure_interfaces, only: procedure_interface, dummy_characteristics
    use declared_types, only: intent_unspecified, intent_in, intent_out, intent_inout
    use procedure_checks, only: check_specific
    use argument_checks, only: argument_check
    use action_syntax, only: read_call, call_spec
    use flint_statements, only: stmt_call
    use flint_lexical, only: lexical_form, describe_token
    use flint_analysis, only: analysis_file, analysis_set
    use bulk_scanner, only: folded_code, lower
    use flint_source, only: line_map
    use syntax, only: statement, classify
    use header_syntax, only: header_spec, read_header
    use semantic_views, only: semantic_source
    use declarations, only: span, attr_allocatable
    use project, only: project_lookup
    use project, only: name_resolution, resolution_label, name_unknown, name_local, name_project, &
        name_dependency, name_intrinsic, name_unavailable, name_unverified, name_ambiguous
    use expression_regions, only: expression_region, region_list, collect_regions, implied_do_spec
    use region_model, only: coverage_complete, coverage_partial, coverage_unsupported, coverage_label
    use expressions, only: parse_complete, parse_unsupported, parse_depth_limit, parse_label
    use concurrent_syntax, only: concurrent_header, concurrent_control, locality_spec, read_concurrent
    use coarray_syntax, only: cobound, coshape_spec, read_coshape
    use format_syntax, only: format_spec, format_item, read_format, format_label, &
        fmt_group, fmt_unlimited, fmt_string, fmt_h, fmt_p, fmt_i, fmt_b, fmt_o, fmt_z, fmt_l, fmt_f, fmt_e, &
        fmt_g, fmt_d, fmt_a, fmt_slash, fmt_colon, fmt_x, fmt_t, fmt_s, fmt_en, fmt_es, fmt_ex, fmt_dt, fmt_at, &
        fmt_tl, fmt_tr, fmt_bn, fmt_bz, fmt_dc, fmt_dp, fmt_lz, fmt_ru, fmt_rd, fmt_rz, fmt_rn, fmt_rc, fmt_rp, &
        fmt_ss, fmt_sp, fmt_lzs, fmt_lzp
    use array_specs, only: array_spec, dimension_spec, read_array_spec
    use scope_syntax, only: scope_parts, construct_link, read_parts
    use statement_forms, only: statement_form, syntax_part, read_form
    use expression_requirements, only: expression_requirement, read_requirement
    use expression_requirements, only: require_any, require_integer, require_logical, require_character, &
        require_numeric, require_ordered, require_real, require_complex, require_real_complex, require_integer_real, &
        require_scalar, require_array, require_scalar_or_vector, &
        requirement_category, requirement_rank
    use expressions, only: expression_tree, read_expression, name_node, reference_node, literal_node, add, subtract
    use expression_bindings, only: bind_references, collect_association_names
    use expressions, only: component_node, triplet_node, coindexed_node, image_node, stat_node, team_node, &
                           team_number_node, notify_node, multiple_node, multiple_triplet_node, node_label
    use symbols, only: local_names
    use binding_maps, only: data_binding, procedure_binding, complex_part_binding, type_parameter_binding
    use declared_types, only: is_optional, is_pointer, is_allocatable, is_assumed_rank, is_assumed_size, &
                              is_procedure, is_assumed_type, is_unlimited
    use expression_types, only: association_table, collect_associations, infer_types
    use type_facts, only: type_fact, reference_binding
    use procedure_resolution, only: choose_specific,bound_signature
    use type_facts, only: kind_unknown, kind_default, kind_double, kind_explicit
    use type_facts, only: arguments_unchecked, arguments_valid, arguments_invalid, arguments_unknown, argument_status_label
    use argument_reasons, only: argument_reason_label
    use expression_access, only: classify_access, statement_access, writer_table, access_label, reason_label, dependency_kind
    use expression_access, only: image_token
    use flint_roles, only: role_argument, role_callee
    use flint_statements, only: stmt_assignment, stmt_format, stmt_function, stmt_subroutine
    implicit none
    private
    public :: semantic_index, analysis_file, region_list, expression_tree, type_fact, reference_binding, statement_access
    public :: procedure_interface, dummy_characteristics
    public :: effect_workspace, statement_effects
    public :: name_resolution, resolution_label, name_unknown, name_local, name_project, name_dependency, &
        name_intrinsic, name_unavailable, name_unverified, name_ambiguous
    public :: processor_model, gfortran_model
    public :: intent_unspecified, intent_in, intent_out, intent_inout
    public :: is_optional, is_pointer, is_allocatable, is_assumed_rank, is_assumed_size, &
              is_procedure, is_assumed_type, is_unlimited
    public :: access_label, reason_label, dependency_kind
    public :: image_token
    public :: name_node, reference_node, literal_node, add, subtract, data_binding, span
    public :: complex_part_binding, type_parameter_binding
    public :: component_node, triplet_node, coindexed_node, image_node, stat_node, team_node, &
              team_number_node, notify_node, multiple_node, multiple_triplet_node, node_label
    public :: concurrent_header, concurrent_control, locality_spec
    public :: cobound, coshape_spec
    public :: array_info,unknown_bound
    public :: storage_info,numeric_storage,character_storage
    public :: attribute_info,attr_pointer,attr_private,attr_public,attr_optional,attr_protected,attr_save, &
        attr_external,attr_intrinsic,attr_allocatable,attr_asynchronous,attr_contiguous,attr_parameter,attr_target, &
        attr_value,attr_volatile,attr_dimension,attr_intent,attr_bind,attr_rank,attr_codimension
    public :: format_spec, format_item, format_label, &
        fmt_group, fmt_unlimited, fmt_string, fmt_h, fmt_p, fmt_i, fmt_b, fmt_o, fmt_z, fmt_l, fmt_f, fmt_e, &
        fmt_g, fmt_d, fmt_a, fmt_slash, fmt_colon, fmt_x, fmt_t, fmt_s, fmt_en, fmt_es, fmt_ex, fmt_dt, fmt_at, &
        fmt_tl, fmt_tr, fmt_bn, fmt_bz, fmt_dc, fmt_dp, fmt_lz, fmt_ru, fmt_rd, fmt_rz, fmt_rn, fmt_rc, fmt_rp, &
        fmt_ss, fmt_sp, fmt_lzs, fmt_lzp
    public :: implied_do_spec
    public :: scope_parts, construct_link, statement_form, syntax_part, array_spec, dimension_spec
    public :: expression_requirement, expression_region
    public :: kind_unknown, kind_default, kind_double, kind_explicit
    public :: arguments_unchecked, arguments_valid, arguments_invalid, arguments_unknown
    public :: argument_status_label, argument_reason_label
    public :: require_any, require_integer, require_logical, require_character, require_numeric, require_ordered
    public :: require_real, require_complex, require_real_complex, require_integer_real
    public :: require_scalar, require_array, require_scalar_or_vector, requirement_category, requirement_rank
    public :: coverage_complete, coverage_partial, coverage_unsupported, coverage_label
    public :: parse_complete, parse_unsupported, parse_depth_limit, parse_label
    public :: header_spec
    public :: lexical_form

    integer, parameter, public :: assignment_unchecked=arguments_unchecked, assignment_valid=arguments_valid, &
        assignment_invalid=arguments_invalid, assignment_unknown=arguments_unknown
    integer, parameter, public :: assignment_assumed_size=1, assignment_destination=2, assignment_types=3, &
        assignment_rank=4, assignment_shape=5, assignment_dispatch=6, assignment_elemental=7, assignment_operand=8
    character(16), parameter, public :: assignment_reason_label(0:8)=[character(16) :: '', 'assumed_size', &
        'destination','types','rank','shape','dispatch','elemental','operand']
    type, public :: assignment_check
        integer :: status=assignment_unchecked, reason=0
        type(reference_binding) :: specific
        logical :: pointer=.false.
    end type
    type, public :: assignment_workspace
        private
        type(region_list) :: regions
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        type(reference_binding), allocatable :: refs(:)
    end type
    type operand_info
        type(section_span) :: spans(15)
        type(type_fact) :: fact
        type(reference_binding) :: ref
        integer :: node=0, extent(15)=-1
    end type
    type assignment_operands
        type(operand_info) :: lhs,rhs,mask
        type(argument_check) :: destination
    end type

    type semantic_index
        type(analysis_file), pointer :: file=>null()
        type(semantic_source), pointer :: context=>null()
        type(statement), allocatable :: items(:),combined(:)
        type(statement), pointer :: scopes(:)=>null()
        type(project_lookup), pointer :: lookup=>null()
        type(analysis_set), allocatable, private :: standalone
        type(local_names), private :: names
        type(association_table), private :: aliases
        logical, private :: typed=.false.,trees=.false.
        type(line_map), allocatable, private :: lines
    contains
        procedure :: build
        procedure :: capture_declarations
        procedure :: resolve_declarations
        procedure :: statement_count
        procedure :: count => statement_count
        procedure :: token_count
        procedure :: spelling
        procedure :: lexical
        procedure :: read_token
        procedure :: location
        procedure :: entity_count
        procedure :: declarator
        procedure :: declaration
        procedure :: provider
        procedure :: resolve_name
        procedure :: regions
        procedure :: format
        procedure :: header
        procedure :: form
        procedure :: parts
        procedure :: shape
        procedure :: array
        procedure :: attributes
        procedure :: storage
        procedure :: requirement
        procedure :: concurrent
        procedure :: may_subscript
        procedure :: translate
        procedure :: parse
        procedure, private :: bind_records, bind_kinds
        generic :: bind => bind_records, bind_kinds
        procedure :: infer
        procedure :: call_binding
        procedure :: assignment
        procedure, private :: assignment_interface
        procedure :: signature
        procedure :: matches_declaration
        procedure, nopass :: effects => classify_access
        procedure :: expression
        procedure :: dependencies
        procedure :: statement_effects => collect_effects
        procedure :: unused_arguments
    end type
    interface
        module subroutine unused_arguments(self,s,tokens,intents)
            class(semantic_index), target, intent(in) :: self
            integer, intent(in) :: s
            integer, allocatable, intent(out) :: tokens(:)
            integer, allocatable, optional, intent(out) :: intents(:)
        end subroutine
        module function assignment(self,s,work) result(answer)
            class(semantic_index), target, intent(in) :: self
            integer, intent(in) :: s
            type(assignment_workspace), optional, target, intent(inout) :: work
            type(assignment_check) :: answer
        end function
        module subroutine capture_operand(v,role,tree,facts,refs,pair)
            type(semantic_source), intent(in) :: v
            integer, intent(in) :: role
            type(expression_tree), intent(in) :: tree
            type(type_fact), intent(in) :: facts(:)
            type(reference_binding), intent(in) :: refs(:)
            type(assignment_operands), intent(inout) :: pair
        end subroutine
        module function assess_assignment(self,current,opening,pair) result(answer)
            class(semantic_index), target, intent(in) :: self
            integer, intent(in) :: current,opening
            type(assignment_operands), intent(in) :: pair
            type(assignment_check) :: answer
        end function
        module subroutine collect_effects(self,s,result,work,concurrent_controls)
            class(semantic_index), target, intent(in) :: self
            integer, intent(in) :: s
            type(statement_effects), intent(inout) :: result
            type(effect_workspace), intent(inout) :: work
            logical, optional, intent(in) :: concurrent_controls
        end subroutine
    end interface
    type, public :: dependency_cursor
        private
        type(writer_table) :: writers
        integer :: previous=0
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        type(reference_binding), allocatable :: bindings(:)
        integer, allocatable :: access(:)
        logical, allocatable :: selectors(:)
    end type
contains
    ! Reuse the classification already done by the summary pass. This is
    ! the primary (uncomposed) declaration view, without expression trees.
    subroutine capture_declarations(self,file,project,i,ok,dependency_path)
        character(*), optional, intent(in) :: dependency_path
        class(semantic_index), target, intent(out) :: self
        type(analysis_file), target, intent(in) :: file
        type(analysis_set), intent(inout) :: project
        integer, intent(in) :: i
        logical, intent(out) :: ok
        call project%capture(i,file,ok,types=.true.,operands=.false.,statements=self%items,dependency_path=dependency_path)
        if (.not.ok) return
        self%file=>file
        self%context=>file%source%index%view
        self%scopes=>self%items
        self%trees=.false.
        self%typed=.false.
    end subroutine

    subroutine build(self,file,trees,types,lookup,processor)
        type(processor_model), optional, intent(in) :: processor
        class(semantic_index), target, intent(out) :: self
        type(analysis_file), target, intent(in) :: file
        logical, optional, intent(in) :: trees,types
        type(project_lookup), optional, target, intent(inout) :: lookup
        if (.not.allocated(file%source%index%view%stmt)) error stop 'flint_semantics: semantic view required'
        self%file=>file
        self%trees=.true.
        self%typed=.true.
        if (present(trees)) self%trees=trees
        if (present(types)) self%typed=types
        if (present(lookup)) self%lookup=>lookup
        self%context=>file%source%index%view
        associate(v=>self%context)
            call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,self%items)
        end associate
        self%scopes=>self%items
        if (.not.self%trees) return
        if (allocated(file%joined%stmt)) then
            self%context=>file%joined
            associate(v=>self%context)
                call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,self%combined)
            end associate
            self%scopes=>self%combined
        end if
        call prepare_names(self,processor)
    end subroutine

    ! Continue from capture_declarations after project linking, while the
    ! same primary source and classification are still alive.
    subroutine resolve_declarations(self,lookup,processor)
        type(processor_model), optional, intent(in) :: processor
        class(semantic_index), intent(inout) :: self
        type(project_lookup), target, intent(inout) :: lookup
        if (.not.associated(self%file)) error stop 'flint_semantics: no declaration index'
        if (self%trees.or.allocated(self%file%joined%stmt)) error stop 'flint_semantics: expected primary declarations'
        self%lookup=>lookup
        self%trees=.true.
        self%typed=.true.
        call prepare_names(self,processor)
    end subroutine

    subroutine prepare_names(self,processor)
        type(processor_model), optional, intent(in) :: processor
        class(semantic_index), intent(inout) :: self
        call self%names%build(self%scopes, self%context%hash, self%context, binding_only=.not. self%typed, &
                              linked=associated(self%lookup),processor=processor)
        if (self%typed) then
            call collect_associations(self%context, self%scopes, self%names, self%aliases, self%lookup)
        else
            call collect_association_names(self%context, self%scopes, self%aliases%names, self%aliases%count)
        end if
    end subroutine

    integer function statement_count(self)
        class(semantic_index), intent(in) :: self
        statement_count = 0
        if (associated(self%file)) statement_count = size(self%file%source%index%view%stmt) - 1
    end function

    ! Token inquiries use the composed context when includes participate.
    integer function token_count(self)
        class(semantic_index), intent(in) :: self
        token_count = 0
        if (associated(self%context)) token_count = size(self%context%lo)
    end function

    subroutine lexical(self,t,form,label)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: t
        type(lexical_form), intent(out) :: form
        logical, optional, intent(in) :: label
        associate(v=>self%context)
            call describe_token(v%text,v%lo,v%hi,v%stmt,t,form,label)
        end associate
    end subroutine

    function spelling(self,t) result(word)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: t
        character(:), allocatable :: word
        call self%read_token(t,word)
    end function

    ! Caller-owned storage avoids shared compiler-generated character
    ! result lengths in threaded clients and can reuse equal-sized buffers.
    subroutine read_token(self,t,word)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: t
        character(:), allocatable, intent(inout) :: word
        integer :: j,n
        associate(v=>self%context)
            if (t<1.or.t>size(v%lo)) error stop 'flint_semantics: token index out of range'
            n=v%hi(t)-v%lo(t)
            if (allocated(word)) then
                if (len(word)/=n) deallocate(word)
            end if
            if (.not.allocated(word)) allocate(character(n) :: word)
            do j=1,n
                word(j:j)=v%text(v%lo(t)+j)
            end do
        end associate
    end subroutine

    ! Locate a context token in the primary source. Exact means its
    ! physical cover spells the token verbatim, not that it is editable.
    subroutine location(self,t,row,col,exact)
        class(semantic_index), intent(inout) :: self
        integer, intent(in) :: t
        integer, intent(out) :: row,col
        logical, optional, intent(out) :: exact
        integer :: primary,a,b
        if (t<1.or.t>size(self%context%lo)) error stop 'flint_semantics: token index out of range'
        primary=t
        if (allocated(self%file%joined%stmt).and.self%trees) primary=self%file%mapping%original_token(t)
        row=0
        col=0
        if (present(exact)) exact=.false.
        if (primary==0) return
        associate(v=>self%file%source%index%view,raw=>self%file%source%text)
            a=v%source_lo(primary)
            b=v%source_hi(primary)
            if (.not.allocated(self%lines)) then
                allocate(self%lines)
                call self%lines%build(raw)
            end if
            call self%lines%locate(a,row,col)
            if (present(exact)) then
                if (b-a==v%hi(primary)-v%lo(primary)) exact=all(raw(a+1:b)==v%text(v%lo(primary)+1:v%hi(primary)))
            end if
        end associate
    end subroutine

    integer function entity_count(self,s)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        entity_count=0
        if (.not.allocated(self%items(s)%decl)) return
        if (allocated(self%items(s)%decl%entities)) entity_count=size(self%items(s)%decl%entities)
    end function

    subroutine declarator(self,s,k,t,shape,primary,coshape)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s,k
        integer, intent(out) :: t
        type(span), intent(out) :: shape
        logical, optional, intent(in) :: primary
        type(coshape_spec), optional, intent(out) :: coshape
        integer :: current,shift
        logical :: original
        if (k<1.or.k>self%entity_count(s)) error stop 'flint_semantics: entity index out of range'
        original=.false.
        if (present(primary)) original=primary
        if (original.or..not.self%trees) then
            t=self%items(s)%decl%entities(k)%tokens%first
            shape = self%items(s)%decl%shape(k)
            if (present(coshape)) then
                associate(v=>self%file%source%index%view)
                    call read_coshape(v, self%items(s)%decl%coshape(k), coshape)
                end associate
            end if
            return
        end if
        call self%translate(s,current,shift)
        if (current==0) then
            t=0
            shape=span()
            return
        end if
        t=self%scopes(current)%decl%entities(k)%tokens%first
        shape = self%scopes(current)%decl%shape(k)
        if (present(coshape)) call read_coshape(self%context, self%scopes(current)%decl%coshape(k), coshape)
    end subroutine

    subroutine provider(self,binding,file,dependency_path)
        class(semantic_index), intent(in) :: self
        type(reference_binding), intent(in) :: binding
        integer, intent(out) :: file
        character(:), allocatable, optional, intent(out) :: dependency_path
        file=0
        if (associated(self%lookup)) call self%lookup%provider(binding,file,dependency_path)
    end subroutine

    subroutine declaration(self,binding,file,t)
        class(semantic_index), intent(in) :: self
        type(reference_binding), intent(in) :: binding
        integer, intent(out) :: file,t
        file=0
        t=binding%declaration_token
        if (t==0.and.associated(self%lookup)) &
            call self%lookup%object_origin(binding%object_owner,binding%object_slot,file,t)
    end subroutine

    ! A token can key a dependency search only in its own source.
    ! Linked locals also have a project slot; verify both identities.
    logical function matches_declaration(self,binding,file_id) result(ok)
        class(semantic_index), intent(in) :: self
        type(reference_binding), intent(in) :: binding
        integer, optional, intent(in) :: file_id
        integer :: file,token
        ok=binding%declaration_token>0.and.binding%declaration_token<=size(self%context%hash)
        if (.not.ok.or.binding%object_slot==0) return
        ok=.false.
        if (.not.present(file_id).or..not.associated(self%lookup)) return
        call self%lookup%object_origin(binding%object_owner,binding%object_slot,file,token)
        ok=file==file_id.and.token==binding%declaration_token
    end function

    ! Cheap necessary condition for a subscript starting with a specified
    ! single-letter name. Calls and other comma lists can also match.
    logical function may_subscript(self,s,letters,region) result(found)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        character(*), intent(in) :: letters
        type(expression_region), optional, intent(in) :: region
        integer :: first,last,t
        character(len(letters)) :: keys
        found=.false.
        keys=lower(letters)
        associate(v=>self%file%source%index%view)
            first=v%stmt(s)+1
            last=v%stmt(s+1)
            if (present(region)) then
                first=region%tokens%first
                last=region%tokens%last
            end if
            do t=first+1,last-1
                if (v%hash(t)==0.or.v%hi(t)-v%lo(t)/=1) cycle
                if (v%hi(t-1)-v%lo(t-1)/=1) cycle
                select case(v%text(v%hi(t-1)))
                case ('(',',')
                    if (index(keys,achar(folded_code(v%text(v%hi(t)))))==0) cycle
                    found=.true.
                    return
                end select
            end do
        end associate
    end function

    subroutine concurrent(self,s,header)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(concurrent_header), intent(out) :: header
        call read_concurrent(self%file%source%index%view,s,self%items(s),header)
    end subroutine

    ! Primary token spans for unit and procedure headers. R1547 shares
    ! its syntax with assignment: retain that ambiguity for callers.
    subroutine header(self,s,h)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(header_spec), intent(out) :: h
        call read_header(self%file%source%index%view,self%items,s,h)
    end subroutine

    subroutine requirement(self,s,region,expected)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(expression_region), intent(in) :: region
        type(expression_requirement), intent(out) :: expected
        call read_requirement(self%file%source%index%view,self%items(s),region,expected)
    end subroutine

    subroutine form(self,s,detail)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(statement_form), intent(out) :: detail
        call read_form(self%file%source%index%view,self%items,s,detail)
    end subroutine

    subroutine parts(self,s,layout)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(scope_parts), intent(out) :: layout
        call read_parts(self%file%source%index%view,self%items,s,layout)
    end subroutine

    function storage(self,s,k) result(info)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s,k
        type(storage_info) :: info
        type(storage_layout) :: layout
        integer :: current,shift,t,scope
        if (.not.self%typed.or..not.self%trees) return
        if (s<1.or.s>self%count()) return
        if (k<1.or.k>self%entity_count(s)) return
        call self%translate(s,current,shift)
        if (current==0) return
        scope=self%scopes(current)%scope
        t=self%scopes(current)%decl%entities(k)%tokens%first
        if (associated(self%lookup)) then
            info=self%lookup%storage(self%context,scope,t)
        else
            call measure_storage(self%context,self%scopes,self%names,scope,layout)
            info=layout%describe(layout%locate(t))
        end if
    end function

    function attributes(self,s,k) result(info)
        use declared_types, only: entity_ref
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s,k
        type(attribute_info) :: info
        type(scope_evidence) :: evidence
        type(entity_ref) :: ref
        integer :: current,shift,t,scope
        if (.not.self%typed.or..not.self%trees) return
        if (s<1.or.s>self%count()) return
        if (k<1.or.k>self%entity_count(s)) return
        call self%translate(s,current,shift)
        if (current==0) return
        associate(v=>self%context)
            scope=self%scopes(current)%scope
            t=self%scopes(current)%decl%entities(k)%tokens%first
            ref=self%names%find(v%text,v%lo,v%hi,v%hash,t,scope,.false.)
            if (ref%statement/=current.or.ref%entity/=k) return
            call evidence%collect(v,self%scopes,self%names,scope)
            info=evidence%describe(v,self%scopes,self%names,current,k)
        end associate
    end function

    function array(self,s,k) result(info)
        use declared_types, only: entity_ref,declaration_facts
        class(semantic_index), intent(inout) :: self
        integer, intent(in) :: s,k
        type(array_info) :: info
        type(entity_ref) :: ref
        type(declaration_facts) :: facts
        integer :: current,shift,t
        if (.not.self%typed.or..not.self%trees) return
        if (k<1.or.k>self%entity_count(s)) return
        call self%translate(s,current,shift)
        if (current==0) return
        associate(v=>self%context)
            t=self%scopes(current)%decl%entities(k)%tokens%first
            ref=self%names%find(v%text,v%lo,v%hi,v%hash,t,self%scopes(current)%scope,.false.)
            if (ref%statement/=current.or.ref%entity/=k) return
            if (associated(self%lookup)) then
                call resolved_facts(v,self%scopes,self%names,ref,facts,info,self%lookup)
            else
                call resolved_facts(v,self%scopes,self%names,ref,facts,info)
            end if
        end associate
    end function

    subroutine shape(self,s,k,spec)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s,k
        type(array_spec), intent(out) :: spec
        type(span) :: tokens
        logical :: deferred
        if (k<1.or.k>self%entity_count(s)) return
        associate(d=>self%items(s)%decl,v=>self%file%source%index%view)
            tokens = d%shape(k)
            if (tokens%first == 0) return
            deferred = d%is_pointer .or. d%has(attr_allocatable)
            call read_array_spec(v,tokens,spec,deferred)
        end associate
    end subroutine

    subroutine format(self,s,spec)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(format_spec), intent(out) :: spec
        if (self%items(s)%kind /= stmt_format) return
        associate(v=>self%file%source%index%view)
            call read_format(v,self%items(s)%code+1,v%stmt(s+1),spec)
        end associate
    end subroutine

    subroutine regions(self,s,list,access)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(region_list), intent(inout) :: list
        logical, optional, intent(in) :: access
        call collect_regions(self%file%source%index%view,s,self%items(s),list,access)
    end subroutine

    subroutine translate(self,s,current,shift)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        integer, intent(out) :: current,shift
        current=s
        shift=0
        if (allocated(self%file%joined%stmt)) call self%file%mapping%translate(s,current,shift)
    end subroutine

    ! Parsing needs no name table. With trees disabled the index retains
    ! only the primary view, even if the file also owns a composed view.
    subroutine parse(self, s, region, tree)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(expression_region), intent(in) :: region
        type(expression_tree), intent(inout) :: tree
        integer :: current, shift

        shift = 0
        if (allocated(self%combined)) call self%translate(s, current, shift)
        associate (r => region%tokens)
            call read_expression(self%context, span(r%first + shift, r%last + shift), tree, &
                                 argument=region%role == role_argument)
        end associate
    end subroutine parse

    integer function expression_scope(self, s) result(scope)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        integer :: current, shift

        current = s
        if (allocated(self%combined)) call self%translate(s, current, shift)
        scope = self%scopes(current)%scope
        ! A prefix selector can use names imported inside this procedure.
        ! In an interface body the body's IMPORT rules also apply here.
        select case(self%scopes(current)%kind)
        case (stmt_function, stmt_subroutine)
            scope = current
        end select
    end function expression_scope

    function resolve_name(self,s,name) result(info)
        class(semantic_index), target, intent(inout) :: self
        integer, intent(in) :: s
        character(*), intent(in) :: name
        type(name_resolution) :: info
        logical :: ok
        integer :: scope
        info%incomplete=.true.
        if (.not.self%trees) return
        if (s<1.or.s>self%statement_count().or.len_trim(name)==0) return
        scope=expression_scope(self,s)
        if (associated(self%lookup)) then
            info=self%lookup%resolve_name(self%context,scope,name)
            return
        end if
        ! A standalone inquiry uses exactly the project visibility rules.
        ! Never switch an existing index's binding identities mid-analysis.
        if (.not.allocated(self%standalone)) then
            allocate(self%standalone)
            call self%standalone%reserve(1)
            call self%standalone%capture(1,self%file,ok,types=.true.,operands=.false.)
            if (.not.ok) return
            call self%standalone%link(.true.,ok)
            if (.not.ok) return
            call self%standalone%select_file(1,self%file,ok)
            if (.not.ok) return
        end if
        if (.not.allocated(self%standalone%imports)) return
        info=self%standalone%imports%resolve_name(self%context,scope,name)
    end function

    ! The tree is read-only after parsing. Bind initializes a parallel
    ! result array; infer refines the entries for this occurrence in place.
    subroutine bind_records(self, s, tree, bindings)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(expression_tree), intent(in) :: tree
        type(reference_binding), allocatable, intent(inout) :: bindings(:)

        if (tree%count == 0) return
        if (allocated(bindings)) then
            if (size(bindings) < tree%count) deallocate(bindings)
        end if
        if (.not. allocated(bindings)) allocate(bindings(max(16, 2 * tree%count)))
        call classify_references(self, s, tree, bindings=bindings(:tree%count))
    end subroutine bind_records

    ! Binding alone needs one integer per node, without declaration links.
    subroutine bind_kinds(self, s, tree, kinds)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(expression_tree), intent(in) :: tree
        integer, allocatable, intent(inout) :: kinds(:)

        if (tree%count == 0) return
        if (allocated(kinds)) then
            if (size(kinds) < tree%count) deallocate(kinds)
        end if
        if (.not. allocated(kinds)) allocate(kinds(max(16, 2 * tree%count)))
        call classify_references(self, s, tree, kinds=kinds(:tree%count))
    end subroutine bind_kinds

    subroutine classify_references(self, s, tree, bindings, kinds)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(expression_tree), intent(in) :: tree
        type(reference_binding), optional, intent(inout) :: bindings(:)
        integer, optional, intent(out) :: kinds(:)
        integer :: scope

        if (.not. self%trees) error stop 'flint_semantics: binding requires trees'
        scope = expression_scope(self, s)
        associate (a => self%aliases)
            if (a%count > 0) then
                call bind_references(self%context, tree, self%scopes, scope, self%names, bindings, &
                                     aliases=a%names(:a%count), kinds=kinds,lookup=self%lookup)
            else
                call bind_references(self%context,tree,self%scopes,scope,self%names,bindings,kinds=kinds,lookup=self%lookup)
            end if
        end associate
    end subroutine classify_references

    subroutine infer(self, s, region, tree, facts, bindings, resolve_data, dummy_slots)
        integer, allocatable, optional, intent(inout) :: dummy_slots(:)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(expression_region), intent(in) :: region
        type(expression_tree), intent(in) :: tree
        type(type_fact), allocatable, intent(inout) :: facts(:)
        type(reference_binding), allocatable, intent(inout) :: bindings(:)
        logical, optional, intent(in) :: resolve_data
        integer :: scope

        if (.not. self%trees .or. .not. self%typed) error stop 'flint_semantics: inference requires trees and types'
        if (present(dummy_slots)) call reset_slots(dummy_slots,tree%count)
        if (tree%root == 0) return
        if (.not. allocated(bindings)) error stop 'flint_semantics: bind before inference'
        if (size(bindings) < tree%count) error stop 'flint_semantics: insufficient bindings for this tree'
        scope = expression_scope(self, s)
        call infer_types(self%context, tree, self%scopes, scope, self%names, facts, self%aliases, &
                         self%lookup, bindings, resolve_data, dummy_slots=dummy_slots)
        if (region%role/=role_callee.or.tree%nodes(tree%root)%kind/=name_node) return
        bindings(tree%root)=self%call_binding(s)
    end subroutine infer

    subroutine reset_slots(slots,n)
        integer, allocatable, intent(inout) :: slots(:)
        integer, intent(in) :: n
        if (allocated(slots)) then
            if (size(slots)<n) deallocate(slots)
        end if
        if (.not.allocated(slots)) allocate(slots(max(16,2*n)))
        slots(:n)=0
    end subroutine

    ! The caller borrows this read-only interface from the current
    ! typed index or linked summary, just like the binding itself.
    function signature(self,binding) result(sig)
        class(semantic_index), target, intent(in) :: self
        type(reference_binding), intent(in) :: binding
        type(procedure_interface), pointer :: sig
        sig=>bound_signature(self%names,self%lookup,binding)
    end function

    integer function assignment_interface(self,scope) result(opening)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: scope
        opening=self%names%assignment_interface(scope)
        if (opening/=0.and.associated(self%lookup)) opening=self%lookup%assignment_interface(self%context,scope)
    end function

    ! Preserve separate CALL regions. Only a resolved specific needs a
    ! temporary argument tree; the callee itself is not a function call.
    function call_binding(self,s,dummy_slots) result(binding)
        integer, allocatable, optional, intent(out) :: dummy_slots(:)
        class(semantic_index), target, intent(in) :: self
        integer, intent(in) :: s
        type(reference_binding) :: binding
        type(procedure_interface), pointer :: sig
        type(expression_tree) :: tree
        type(reference_binding), allocatable :: refs(:)
        type(type_fact), allocatable :: facts(:)
        type(argument_check) :: checked
        type(call_spec) :: invocation
        integer :: target,current,shift,base,scope,t,start,last
        integer, allocatable :: candidates(:)
        if (.not.self%typed.or..not.self%trees) return
        call self%translate(s,current,shift)
        scope=expression_scope(self,s)
        associate(v=>self%context)
            associate(item=>self%scopes(current))
                start=item%code
                if (item%kind/=stmt_call) then
                    if (item%action_kind/=stmt_call.or.item%action==0) return
                    start=item%action
                end if
            end associate
            last=v%stmt(current+1)
            invocation=read_call(v,start,last)
            t=invocation%procedure_name
            if (t==0.or.invocation%designator%first/=t.or.invocation%designator%last/=t) return
            if (associated(self%lookup)) then
                target=self%lookup%specific_procedure(v,scope,t,stmt_subroutine,candidates)
            else
                target=self%names%local_specific(v,self%scopes,t,scope,stmt_subroutine,candidates)
            end if
            if (target==0.and..not.allocated(candidates)) return
            if (target/=0) call record_target()
            call read_expression(v,span(t,last),tree)
            if (tree%root==0) return
            base=tree%root
            if (tree%nodes(base)%kind==reference_node) base=tree%nodes(base)%child
            if (tree%nodes(base)%kind/=name_node) return
            allocate(refs(tree%count))
            call classify_references(self,s,tree,bindings=refs)
            call infer_types(v,tree,self%scopes,scope,self%names,facts,self%aliases,self%lookup,refs,arguments_only=.true.)
            if (allocated(candidates)) then
                target=choose_specific(v,tree,base,facts,self%names,self%lookup,candidates)
                if (target==0) return
                call record_target()
            end if
            sig=>self%signature(binding)
            if (.not.associated(sig)) return
            if (.not.allocated(sig%dummy)) return
            call check_specific(sig,v,tree,base,facts,refs,checked,binding%project_subroutine,self%names%processor, &
                                self%lookup,call_slots=dummy_slots)
            binding%argument_status=checked%status
            binding%argument_reason=checked%reason
        end associate
    contains
        subroutine record_target()
            binding%kind=procedure_binding
            if (associated(self%lookup)) then
                binding%project_subroutine=target
            else
                binding%local_subroutine=target
            end if
        end subroutine
    end function

    subroutine expression(self,s,region,tree,facts,bindings,access,selectors,resolve_data,dummy_slots)
        integer, allocatable, optional, intent(inout) :: dummy_slots(:)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(expression_region), intent(in) :: region
        type(expression_tree), intent(inout) :: tree
        type(type_fact), allocatable, intent(inout) :: facts(:)
        type(reference_binding), allocatable, intent(inout) :: bindings(:)
        integer, allocatable, optional, intent(inout) :: access(:)
        logical, allocatable, optional, intent(inout) :: selectors(:)
        logical, optional, intent(in) :: resolve_data
        logical :: track
        if (.not.self%trees) error stop 'flint_semantics: build with trees enabled'
        if (present(access).neqv.present(selectors)) error stop 'flint_semantics: pass both access and selectors'
        track=present(access)
        if (present(resolve_data)) track=track.or.resolve_data
        if (track.and..not.self%typed) error stop 'flint_semantics: resolving data requires types'
        call self%parse(s, region, tree)
        call self%bind(s, tree, bindings)
        if (.not. self%typed .or. tree%root == 0) then
            if (present(dummy_slots)) call reset_slots(dummy_slots,tree%count)
            return
        end if
        call self%infer(s, region, tree, facts, bindings, track,dummy_slots)
        if (present(access)) call self%effects(tree, bindings, region%role, access, selectors)
    end subroutine expression

    subroutine dependencies(self,s,list,uses,cursor,track_writes)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(region_list), intent(in) :: list
        type(statement_access), intent(inout) :: uses
        type(dependency_cursor), optional, target, intent(inout) :: cursor
        logical, optional, intent(in) :: track_writes
        type(dependency_cursor), target :: local
        type(dependency_cursor), pointer :: work
        integer :: k,current,shift
        work=>local
        if (present(cursor)) work=>cursor
        call uses%reset()
        do k=1,list%count
            call self%expression(s,list%items(k),work%tree,work%facts,work%bindings,work%access,work%selectors)
            if (work%tree%root==0) then
                uses%parsed=.false.
            else
                call uses%append(work%tree,work%bindings,work%facts,list%items(k)%role,work%access,work%selectors)
            end if
        end do
        if (.not.present(cursor)) return
        if (present(track_writes)) then
            if (.not.track_writes) return
        end if
        call self%translate(s,current,shift)
        if (current/=cursor%previous+1) cursor%writers%barrier=s-1
        call cursor%writers%connect(uses, s, size(self%context%hash), self%items(s)%kind == stmt_assignment .and. &
            list%complete().and.self%items(s)%code==self%file%source%index%view%stmt(s)+1)
        cursor%previous=current
    end subroutine
end module
