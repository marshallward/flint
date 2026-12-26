! Expression roles, selector visibility and intrinsic results.
program test_expressions
    use frontend, only: analysis_request, source_file, analyze_buffer
    use preprocessing, only: options
    use expression_regions, only: region_list, collect_regions
    use flint_roles, only: role_count, role_label, role_lhs, role_rhs, role_input, role_output
    use expression_access, only: root_access, access_label, write_value
    use expressions, only: expression_tree, read_expression, multiply
    use expression_types, only: association_table, collect_associations, infer_types
    use declared_types, only: floating, whole
    use type_facts, only: type_fact
    use symbols, only: local_names
    use syntax, only: statement, classify
    implicit none
    call check_roles()
    call check_associations()
    call check_expression_results()
    call check_intrinsic_catalog()
    call check_intrinsic_arguments()
    call check_reduction_arguments()
    call check_dummy_requirements()
    call check_integer_evidence()
contains
    subroutine check_integer_evidence()
        use array_characteristics, only: trip_count,unknown_bound
        use integer_values, only: integer_stack,integer_limit,reduce_integer
        use expressions, only: literal_node,name_node,negative,reference_node,subtract,divide
        use intrinsic_catalog, only: intrinsic_id
        type(integer_stack) :: stack
        if (trip_count(5,2,-2)/=2.or.trip_count(2,5,-2)/=0) error stop 'descending progression'
        if (trip_count(1,1,0)/=-1.or.trip_count(1,unknown_bound,1)/=-1) error stop 'unsupported progression'
        if (trip_count(-huge(0)+1,huge(0),1)/=-1) error stop 'unrepresentable trip count'
        if (stack%apply(negative,0)) error stop 'missing operand'
        if (.not.stack%apply(literal_node,2)) error stop 'literal operand'
        if (.not.stack%apply(name_node,5)) error stop 'resolved operand'
        if (stack%result()/=unknown_bound) error stop 'unfinished expression'
        if (.not.stack%apply(subtract,0)) error stop 'binary operation'
        if (stack%result()/=-3) error stop 'operand order'
        if (.not.stack%apply(reference_node,1,intrinsic_id('abs'))) error stop 'intrinsic operation'
        if (stack%result()/=3) error stop 'intrinsic result'
        if (.not.stack%apply(literal_node,0)) error stop 'zero operand'
        if (stack%apply(divide,0)) error stop 'division by zero'
        call stack%reset()
        if (stack%result()/=unknown_bound) error stop 'stale formula'
        if (reduce_integer('sum',[integer_limit,1])/=unknown_bound) error stop 'overflow in reduction'
        if (reduce_integer('minval',[unknown_bound,1])/=unknown_bound) error stop 'unknown element'
        if (reduce_integer('product',[integer::])/=1) error stop 'empty product'
    end subroutine

    subroutine check_dummy_requirements()
        use argument_checks, only: dummy_requirement, argument_check
        use declared_types, only: attributes_known, is_pointer, is_optional
        use type_facts, only: reference_binding, arguments_valid, arguments_invalid, arguments_unknown
        use expression_requirements, only: expression_requirement
        use expressions, only: name_node
        type(dummy_requirement), parameter :: rule=dummy_requirement(expression_requirement(), &
            conflict=1,missing=2,required=ior(is_pointer,is_optional))
        type(argument_check) :: answer
        type(reference_binding) :: binding
        type(type_fact) :: fact

        ! The same dummy can be tested independently of a procedure name.
        binding%attributes=is_pointer
        call answer%apply(rule,name_node,fact,binding)
        if (answer%status/=arguments_unknown) error stop 'Missing attribute evidence'
        binding%attributes=ior(attributes_known,is_pointer)
        call answer%apply(rule,name_node,fact,binding)
        if (answer%status/=arguments_invalid.or.answer%reason/=1) error stop 'Known attribute conflict'
        answer=argument_check()
        binding%attributes=ior(is_optional,is_pointer)
        call answer%apply(rule,name_node,fact,binding)
        if (answer%status/=arguments_valid) error stop 'Positive attribute evidence'
    end subroutine

    subroutine check_roles()
        integer :: role, mode

        do role = 1, role_count
            if (len_trim(role_label(role)) == 0) error stop 'Empty role label'
            if (any(role_label(:role-1) == role_label(role))) error stop 'Duplicate role label'
            mode = root_access(role)
            if (mode < 1 .or. mode > size(access_label)) error stop 'Missing root access mode'
        end do
        if (root_access(role_lhs) /= write_value .or. root_access(role_input) /= write_value) &
            error stop 'Expected a definition site'
        if (access_label(root_access(role_rhs)) /= 'read' .or. access_label(root_access(role_output)) /= 'read') &
            error stop 'Expected a value expression'
    end subroutine check_roles

    subroutine check_associations()
        logical :: ok
        character(*), parameter :: code='integer :: i; real :: x; associate(i=>x,x=>i); print *,i,x; end associate; end'
        type(source_file) :: file
        type(options) :: opts
        type(statement), allocatable :: st(:)
        type(local_names) :: local
        type(association_table) :: table
        type(region_list) :: regions
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        integer :: j
        file%text=transfer(code,[' '])
        call analyze_buffer('memory',opts,analysis_request(semantic=.true.),file,ok)
        if (.not.ok) error stop 'ASSOCIATE input failed'
        associate(v=>file%index%view)
            call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,st)
            call local%build(st,v%hash)
            call collect_associations(v,st,local,table)
            if (table%count/=2) error stop 'Expected two associations'
            if (table%values(1)%category/=floating.or.table%values(2)%category/=whole) &
                error stop 'Selector captured a sibling association'
            call collect_regions(v,4,st(4),regions)
            if (regions%count/=2) error stop 'Missing output items'
            do j=1,2
                call read_expression(v,regions%items(j)%tokens,tree)
                if (tree%root==0) error stop 'Missing associate name'
                call infer_types(v,tree,st,st(4)%scope,local,facts,table)
                if (facts(tree%root)%associate_token/=table%names(j)%token) error stop 'Wrong alias identity'
            end do
        end associate
    end subroutine check_associations

    subroutine check_expression_results()
        use expression_results, only: include_rank, complex_result, binary_result
        use flint_semantics, only: kind_default, kind_explicit, kind_unknown, expression_requirement, &
            require_character, require_scalar, require_scalar_or_vector
        use type_facts, only: same_kind
        use declared_types, only: string_type
        type(type_fact) :: a, b, f
        type(expression_requirement) :: expected
        integer :: rank
        logical :: conflict

        rank = 0
        call include_rank(rank, -1, conflict)
        if (rank /= -1 .or. conflict) error stop 'Unknown rank treated as scalar'
        call include_rank(rank, 2, conflict)
        if (rank /= 2 .or. conflict) error stop 'Array rank lost'
        call include_rank(rank, 0, conflict)
        if (rank /= 2 .or. conflict) error stop 'Scalar expansion'
        call include_rank(rank, 1, conflict)
        if (.not.conflict) error stop 'Expected rank conflict'
        a = type_fact(floating, 0)
        b = type_fact(floating, 0)
        call a%set_selector('wp',3)
        call b%set_selector('wp',4)
        f = complex_result(a,b)
        if (f%kind_form /= kind_unknown) error stop 'Same spelling overrode different kind origins'
        b = type_fact(whole, 2)
        call b%set_kind(kind_default)
        f = binary_result(multiply,a,b)
        if (f%category /= floating .or. f%rank /= 2 .or. f%kind /= 'wp' .or. f%kind_owner /= 3) &
            error stop 'Mixed numeric result lost symbolic kind or rank'
        if (f%kind_form /= kind_explicit) error stop 'Lost kind form'

        expected = expression_requirement(1206,require_character,require_scalar,default_kind=.true.)
        a = type_fact(string_type, 0)
        call a%set_kind(kind_default)
        b = a
        call b%set_selector('default',0)
        if (same_kind(a,b)) error stop 'Identifier DEFAULT treated as default kind'
        if (expected%compare(a)/='agrees'.or.expected%compare(b)/='unknown') error stop 'Kind requirement'
        expected%rank = require_scalar_or_vector
        a%rank = 2
        if (expected%compare(a)/='conflict') error stop 'Rank requirement'
    end subroutine check_expression_results

    subroutine check_intrinsic_catalog()
        use intrinsic_catalog, only: intrinsic_name, intrinsic_id, procedures, modeled_count, forms, &
                                     no_rule, generic_subroutine, environment_procedure, c_procedure
        integer :: i,id

        do i=1,size(procedures)
            associate(entry=>procedures(i))
                id=intrinsic_id(trim(entry%name))
                if (id/=i.or..not.intrinsic_name(entry%name)) error stop 'Catalog order or duplicate'
                id=intrinsic_id(entry%name,modeled_only=.true.)
                if (i<=modeled_count) then
                    if (id/=i.or.entry%rule==no_rule) error stop 'Missing modeled procedure'
                    if (entry%form<1.or.entry%form>size(forms)) error stop 'Missing argument form'
                else
                    if (id/=0.or.entry%rule/=no_rule.or.entry%form/=0) error stop 'Unexpected modeled procedure'
                end if
            end associate
        end do
        if (intrinsic_name('selected_real_kind_more').or.intrinsic_name('')) error stop 'Partial catalog match'
        if (procedures(intrinsic_id('get_environment_variable'))%family/=generic_subroutine) &
            error stop 'Long procedure name'
        if (procedures(intrinsic_id('compiler_version'))%family/=environment_procedure.or. &
            procedures(intrinsic_id('c_sizeof'))%family/=c_procedure) error stop 'Lost module provider'
    end subroutine check_intrinsic_catalog

    subroutine check_reduction_arguments()
        use intrinsic_catalog, only: intrinsic_id, procedures, forms
        use intrinsic_arguments, only: argument_map, match_arguments, matched
        use declared_types, only: boolean
        character(*), parameter :: code='program p; print *,sum(a,x); end'
        type(source_file) :: file
        type(statement), allocatable :: st(:)
        type(region_list) :: regions
        type(expression_tree) :: tree
        type(argument_map) :: args
        type(type_fact), allocatable :: facts(:)
        integer :: base,x
        logical :: ok
        file%text=transfer(code,[' '])
        call analyze_buffer('memory',options(),analysis_request(semantic=.true.),file,ok)
        if (.not.ok) error stop 'Reduction input'
        associate(v=>file%index%view,form=>forms(procedures(intrinsic_id('sum'))%form))
            call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,st)
            call collect_regions(v,2,st(2),regions)
            call read_expression(v,regions%items(1)%tokens,tree)
            base=tree%nodes(tree%root)%child
            x=tree%nodes(tree%nodes(base)%next)%next
            call match_arguments(form,v,tree,base,args)
            if (args%status/=matched.or.args%unresolved/=x.or.any(args%value(2:)/=0)) error stop 'Premature DIM'
            allocate(facts(tree%count))
            facts(x)=type_fact(boolean,0)
            call match_arguments(form,v,tree,base,args,facts)
            if (args%unresolved/=0.or.any(args%value(2:3)/=[0,x])) error stop 'Scalar MASK'
            facts(x)=type_fact(whole,0)
            call match_arguments(form,v,tree,base,args,facts)
            if (args%unresolved/=0.or.any(args%value(2:3)/=[x,0])) error stop 'Integer DIM'
        end associate
    end subroutine

    subroutine check_intrinsic_arguments()
        use declarations, only: spelling
        use intrinsic_catalog, only: intrinsic_id, procedures, forms, argument_form
        use intrinsic_arguments, only: argument_map, match_arguments, matched, missing_argument, extra_argument, &
            unknown_keyword, duplicate_argument, positional_after_keyword, section_argument
        use expressions, only: name_node, literal_node
        logical :: ok
        character(*), parameter :: code='program p; x=size(kind=4,array=a); x=size(dim=1); x=size(a,1,4,4); '// &
            'x=size(a,fake=1); x=size(a,array=b); x=size(array=a,1); x=size(a,:); x=allocated(scalar=s); '// &
            'x=num_images(team_number=t); x=max(a2=y,a1=x,a999999999999999=z); x=max(1,2,a2=3); '// &
            'x=min(a1=1,a3=2); x=min(1,2,a3=3,a3=4); x=max(1,a01=2); x=size(a,1,4,y); end'
        integer, parameter :: expected(*)=[matched,missing_argument,extra_argument,unknown_keyword, &
            duplicate_argument,positional_after_keyword,section_argument,matched,matched,matched, &
            duplicate_argument,missing_argument,duplicate_argument,unknown_keyword,matched]
        type(source_file) :: file
        type(statement), allocatable :: st(:)
        type(region_list) :: regions
        type(expression_tree) :: tree
        type(argument_map) :: args
        type(argument_form) :: form
        integer :: s,base,id

        file%text=transfer(code,[' '])
        call analyze_buffer('memory',options(),analysis_request(semantic=.true.),file,ok)
        if (.not.ok) error stop 'Argument input failed'
        associate(v=>file%index%view)
            call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,st)
            do s=2,size(expected)+1
                call collect_regions(v,s,st(s),regions)
                if (regions%count/=1) error stop 'Missing argument fixture'
                call read_expression(v,regions%items(1)%tokens,tree)
                if (tree%root==0) error stop 'Missing argument tree'
                base=tree%nodes(tree%root)%child
                id=intrinsic_id(spelling(v%text,v%lo,v%hi,tree%nodes(base)%token))
                if (id==0) error stop 'Unknown argument fixture'
                form=forms(procedures(id)%form)
                ! Exercise a fourth slot without adding a new language rule.
                if (s==size(expected)+1) form%dummy(4)='fourth'
                call match_arguments(form,v,tree,base,args)
                if (args%status/=expected(s-1)) error stop 'Wrong argument association status'
                if (s==2) then
                    if (args%value(2)/=0.or..not.all(args%by_name([1,3]))) error stop 'Lost optional position'
                    if (tree%nodes(args%value(1))%kind/=name_node.or.tree%nodes(args%value(3))%kind/=literal_node) &
                        error stop 'Keyword wrapper in actual values'
                end if
                if (s==size(expected)+1) then
                    if (args%value(4)==0.or.any(args%by_name)) error stop 'Stale keyword state'
                end if
            end do
        end associate
    end subroutine check_intrinsic_arguments
end program test_expressions
