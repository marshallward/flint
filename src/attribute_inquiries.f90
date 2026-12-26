! Clause 8 evidence is local to a semantic view. Keep source sites out
! of the compact binding mask and out of processor-independent summaries.
module attribute_inquiries
    use declarations, only: span, spelling, attribute_kind, attr_save, attr_allocatable, attr_parameter, &
        attr_pointer, attr_target, attr_dimension, attr_codimension, attr_intrinsic, attr_rank, attr_external
    use semantic_views, only: semantic_source
    use syntax, only: statement
    use declared_types, only: declaration_lookup,entity_ref,declared_shape,is_constant,read_specification,whole, &
        declaration_facts,facts_for,is_assumed_shape,is_allocatable,is_pointer,unknown,derived
    use intrinsic_catalog, only: intrinsic_id,procedures,kind_check,size_check
    use array_specs, only: element_count
    use declaration_regions, only: declaration_type
    use region_model, only: region_list
    use flint_roles, only: role_kind,role_type_source,role_length
    use expressions, only: expression_tree,read_expression,parse_complete,name_node,literal_node,group_node, &
        positive,negative,power,multiply,divide,add,subtract,array_node,reference_node
    use flint_statements, only: stmt_program,stmt_module,stmt_submodule,stmt_subroutine,stmt_function, &
        stmt_declaration,stmt_save,stmt_data,stmt_common,stmt_parameter,stmt_optional,stmt_volatile, &
        stmt_equivalence,stmt_public,stmt_private,stmt_type,stmt_entry
    use procedure_headers, only: header_spec,read_procedure_header
    use statement_forms, only: statement_form,read_form
    use specification_syntax, only: next_parameter
    implicit none
    private
    public :: attribute_info,scope_evidence
    integer, parameter :: dummy_site=-1,result_site=-2,data_site=-3,common_site=-4
    type attribute_info
        integer :: name=0,dummy=0,result_name=0,initializer=0,data_object=0,common_object=0,save_all=0
        integer :: first(attr_codimension)=0,repeated(attr_codimension)=0
        logical :: scope_save=.false.,saved=.false.,incomplete=.false.
        logical :: automatic_known=.false.,automatic=.false.
        logical, private :: conflict(801:893)=.false.
    contains
        procedure :: violates
        procedure, private :: record
    end type
    type site
        integer :: declaration,kind,token
    end type
    ! One scan for all entities at a BLOCK exit. Only separate evidence
    ! needs temporary storage; inline sites already belong to the parser.
    type scope_evidence
        private
        type(site), allocatable :: sites(:)
        integer :: count=0,save_all=0,save_count=0
        logical :: incomplete=.false.
    contains
        procedure :: collect
        procedure :: describe
    end type
contains
    logical function violates(self,c)
        class(attribute_info), intent(in) :: self
        integer, intent(in) :: c
        violates=.false.
        if (c>=lbound(self%conflict,1).and.c<=ubound(self%conflict,1)) violates=self%conflict(c)
    end function

    subroutine record(self,kind,t)
        class(attribute_info), intent(inout) :: self
        integer, intent(in) :: kind,t
        integer :: earlier
        if (kind<1.or.kind>size(self%first).or.t==0) return
        earlier=self%first(kind)
        if (earlier==0) then
            self%first(kind)=t
        else
            self%first(kind)=min(earlier,t)
            if (self%repeated(kind)==0.or.max(earlier,t)<self%repeated(kind)) self%repeated(kind)=max(earlier,t)
            self%conflict(815)=.true.
        end if
    end subroutine

    subroutine collect(self,v,items,names,scope)
        class(scope_evidence), intent(out) :: self
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        class(declaration_lookup), intent(in) :: names
        integer, intent(in) :: scope
        type(statement_form) :: form
        type(span) :: value
        integer :: s,i,t,k,first,last,object
        first=scope+1
        last=items(scope)%closing-1
        ! A headerless main has a synthetic scope beyond the statements.
        if (scope>=size(v%stmt)) first=1
        if (last<0) last=size(v%stmt)-1
        if (items(scope)%kind==stmt_function.or.items(scope)%kind==stmt_subroutine) call header(scope)
        do s=first,min(last,size(v%stmt)-1)
            if (items(s)%scope/=scope) cycle
            select case(items(s)%kind)
            case(stmt_declaration)
                if (allocated(items(s)%decl)) then
                    if (items(s)%decl%has(attr_save)) self%save_count=self%save_count+1
                end if
                cycle
            case(stmt_entry)
                call header(s)
                cycle
            case(stmt_parameter)
                i=items(s)%code
                do while(next_parameter(v,i,v%stmt(s+1),t,value))
                    call add(t,attr_parameter,t)
                end do
                cycle
            case(stmt_optional:stmt_volatile,stmt_public,stmt_private,stmt_data)
                if (items(s)%kind==stmt_equivalence) cycle
                t=items(s)%code
                k=attribute_kind(spelling(v%text,v%lo,v%hi,t))
                if (items(s)%kind==stmt_common) k=common_site
                if (k==attr_save) then
                    self%save_count=self%save_count+1
                    if (t==v%stmt(s+1)) then
                        self%save_all=t
                        cycle
                    end if
                end if
            case default
                cycle
            end select
            call read_form(v,items,s,form)
            if (.not.form%complete) self%incomplete=.true.
            object=0
            do i=1,form%count
                associate(part=>form%parts(i))
                    t=part%tokens%first
                    select case(part%role)
                    case('object','access_id')
                        object=t
                        call add(t,k,t)
                    case('array_spec')
                        if (k/=attr_dimension) call add(object,attr_dimension,t-1)
                    case('coarray_spec')
                        if (k/=attr_codimension) call add(object,attr_codimension,t-1)
                    case('data_object','implied_object')
                        if (items(s)%kind==stmt_data.and.v%hash(t)/=0) call add(t,data_site,t)
                    end select
                end associate
            end do
        end do
    contains
        subroutine header(opening)
            integer, intent(in) :: opening
            type(header_spec) :: h
            integer :: j
            call read_procedure_header(v,items(opening),opening,h)
            if (.not.h%complete) self%incomplete=.true.
            do j=h%arguments%first+1,h%arguments%last-1,2
                call add(j,dummy_site,j)
            end do
            if (items(scope)%kind/=stmt_function) return
            j=merge(h%result_name,h%name,h%result_name/=0)
            call add(j,result_site,j)
        end subroutine

        subroutine add(name,kind,token)
            integer, intent(in) :: name,kind,token
            type(entity_ref) :: ref
            type(site), allocatable :: more(:)
            if (name<=0.or.kind==0) return
            if (v%hash(name)==0) return
            ref=names%find(v%text,v%lo,v%hi,v%hash,name,scope,.false.)
            if (ref%entity<=0) return
            if (.not.allocated(self%sites)) allocate(self%sites(8))
            if (self%count==size(self%sites)) then
                allocate(more(2*self%count))
                more(:self%count)=self%sites
                call move_alloc(more,self%sites)
            end if
            self%count=self%count+1
            self%sites(self%count)=site(ref%name,kind,token)
        end subroutine
    end subroutine

    ! 8.3: examine the effective bounds and type parameters, not the
    ! computed extent. Even n:n has a nonconstant bound when n is a dummy.
    subroutine classify_automatic(v,items,names,s,k,a)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        class(declaration_lookup), intent(in) :: names
        integer, intent(in) :: s,k
        type(attribute_info), intent(inout) :: a
        type(region_list) :: regions
        type(expression_tree) :: tree
        type(entity_ref) :: ref
        type(span) :: shape,length
        integer :: scope,i
        logical :: uncertain

        a%automatic_known=.true.
        if (a%dummy/=0) return
        scope=items(s)%scope
        ref=names%find(v%text,v%lo,v%hi,v%hash,a%name,scope,.false.)
        shape=declared_shape(items,ref)
        if (shape%first/=0) call regions%bounds(v,shape%first,shape%last)
        associate(d=>items(s)%decl)
            length=d%entities(k)%length_spec()
            if (length%first/=0) then
                call regions%add(length%first,length%last,role_length)
            else
                call declaration_type(v,regions,d%spec)
            end if
        end associate
        uncertain=.not.regions%complete().or.(a%first(attr_dimension)/=0.and.shape%first==0)
        do i=1,regions%count
            associate(r=>regions%items(i))
                select case(r%role)
                case(role_kind)
                    cycle
                case(role_type_source)
                    uncertain=.true.
                case default
                    call classify_expression(r%tokens)
                    if (a%automatic) return
                end select
            end associate
        end do
        a%automatic_known=.not.uncertain
    contains
        ! Only value operands of supported intrinsic arithmetic count.
        ! A name inside KIND(x), for example, need not supply a value.
        subroutine classify_expression(tokens)
            type(span), intent(in) :: tokens
            type(entity_ref) :: operand
            integer :: j,t,p
            logical :: runtime
            runtime=.false.
            call read_expression(v,tokens,tree)
            if (tree%status/=parse_complete) then
                uncertain=.true.
                return
            end if
            do j=1,tree%count
                select case(tree%nodes(j)%kind)
                case(literal_node,group_node,positive,negative,power,multiply,divide,add,subtract,array_node)
                    cycle
                case(name_node)
                    p=tree%nodes(j)%parent
                    if (p/=0) then
                        if (tree%nodes(p)%kind==reference_node) cycle ! handled at the reference
                    end if
                    t=tree%nodes(j)%token
                    operand=names%find(v%text,v%lo,v%hi,v%hash,t,scope,.true.)
                    if (operand%entity<=0.or.operand%callable) then
                        uncertain=.true.
                        return
                    end if
                    associate(spec=>items(operand%statement)%decl%spec)
                        associate(info=>read_specification(v,spec%first,spec%last))
                            if (info%category/=whole) then
                                uncertain=.true.
                                return
                            end if
                        end associate
                    end associate
                    if (iand(operand%attributes,is_constant)==0) runtime=.true.
                case(reference_node)
                    if (.not.inquiry(j,runtime)) then
                        uncertain=.true.
                        return
                    end if
                case default
                    uncertain=.true.
                    return
                end select
            end do
            a%automatic=runtime
        end subroutine

        ! 10.1.12 paragraph 1(6): only the property being queried matters.
        ! Limit this to a visible intrinsic with one bare data argument.
        logical function inquiry(j,runtime) result(known)
            integer, intent(in) :: j
            logical, intent(inout) :: runtime
            integer :: head,arg,t,id
            type(entity_ref) :: operand
            type(declaration_facts) :: info
            known=.false.
            head=tree%nodes(j)%child
            if (tree%nodes(head)%kind/=name_node) return
            arg=tree%nodes(head)%next
            if (arg==0) return
            if (tree%nodes(arg)%kind/=name_node.or.tree%nodes(arg)%next/=0) return
            t=tree%nodes(head)%token
            id=intrinsic_id(spelling(v%text,v%lo,v%hi,t))
            if (id==0) return
            if (.not.names%allows_intrinsic(v,items,t,scope,.false.)) return
            t=tree%nodes(arg)%token
            operand=names%find(v%text,v%lo,v%hi,v%hash,t,scope,.true.)
            if (operand%entity<=0.or.operand%callable) return
            info=facts_for(v,items,operand,names)
            select case(procedures(id)%check)
            case(kind_check)
                known=info%spec%category/=unknown.and.info%spec%category/=derived
            case(size_check)
                if (info%rank<=0) return
                if (iand(info%attributes,is_assumed_shape)/=0.or. &
                    (iand(info%attributes,ior(is_allocatable,is_pointer))/=0.and.info%shape%first/=0)) then
                    runtime=.true.
                    known=.true.
                else
                    known=element_count(v,info%shape,info%rank,upper_vector=info%upper_vector, &
                        lower_vector=info%lower_vector)>=0
                end if
            end select
        end function
    end subroutine

    function describe(self,v,items,names,s,k) result(a)
        class(scope_evidence), intent(in) :: self
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        class(declaration_lookup), intent(in) :: names
        integer, intent(in) :: s,k
        type(attribute_info) :: a
        type(span) :: shape,coshape
        integer :: j,kind,scope
        logical :: pointer,constant,variable,restricted
        logical :: seen(attr_codimension)
        scope=items(s)%scope
        a%incomplete=self%incomplete
        a%save_all=self%save_all
        a%conflict(893)=self%save_all/=0.and.self%save_count>1
        associate(d=>items(s)%decl,e=>items(s)%decl%entities(k))
            a%name=e%tokens%first
            a%initializer=e%initialization%first
            shape=e%shape()
            coshape=e%coshape()
            seen=.false.
            do j=1,size(d%attributes)
                kind=d%attributes(j)%kind
                if (kind<1.or.kind>size(seen)) cycle
                if (seen(kind)) a%conflict(801)=.true.
                seen(kind)=.true.
                ! 8.2 paragraph 2 permits declarator overrides.
                if (kind==attr_dimension.and.shape%first/=0) cycle
                if (kind==attr_codimension.and.coshape%first/=0) cycle
                call a%record(kind,d%attributes(j)%first)
            end do
            call a%record(attr_dimension,shape%first)
            call a%record(attr_codimension,coshape%first)
            a%conflict(807)=d%is_parameter.and.a%initializer==0
        end associate
        do j=1,self%count
            associate(p=>self%sites(j))
                if (p%declaration/=a%name) cycle
                select case(p%kind)
                case(dummy_site)
                    if (a%dummy==0) a%dummy=p%token
                case(result_site)
                    a%result_name=p%token
                case(data_site)
                    if (a%data_object==0) a%data_object=p%token
                case(common_site)
                    a%common_object=p%token
                case default
                    call a%record(p%kind,p%token)
                end select
            end associate
        end do
        associate(f=>a%first)
            pointer=f(attr_pointer)/=0
            constant=f(attr_parameter)/=0
            variable=.not.constant.and.f(attr_external)==0.and.f(attr_intrinsic)==0.and.items(scope)%kind/=stmt_type
            restricted=a%dummy/=0.or.a%result_name/=0.or.a%common_object/=0
            a%conflict(815)=a%conflict(815).or.(f(attr_rank)/=0.and.f(attr_dimension)/=0)
            a%conflict(866)=pointer.and.f(attr_target)/=0
            a%conflict(854)=pointer.and.any(f([attr_allocatable,attr_intrinsic,attr_target,attr_codimension])/=0)
            a%conflict(861)=constant.and.f(attr_save)/=0
            a%conflict(862)=restricted.and.f(attr_save)/=0
            if (a%initializer/=0.and.items(scope)%kind/=stmt_type) then
                a%conflict(808)=a%dummy/=0.or.a%result_name/=0.or.f(attr_allocatable)/=0
                a%conflict(811)=pointer.neqv.(spelling(v%text,v%lo,v%hi,a%initializer)=='=>')
            end if
            if (.not.variable) return
            call classify_automatic(v,items,names,s,k,a)
            if (.not.a%automatic_known) a%incomplete=.true.
            ! C814 includes implied SAVE. C862 concerns explicit
            ! specification. R859 without a list includes only allowed items.
            if (a%automatic.and.f(attr_save)/=0) then
                a%conflict(814)=.true.
                a%conflict(862)=.true.
            end if
            if (restricted) return
            a%scope_save=any(items(scope)%kind==[stmt_program,stmt_module,stmt_submodule])
            if (a%automatic.and.(a%scope_save.or.a%initializer/=0.or.a%data_object/=0)) a%conflict(814)=.true.
            if (a%automatic.or..not.a%automatic_known) return
            a%saved=a%scope_save.or.f(attr_save)/=0.or.a%initializer/=0.or.a%data_object/=0.or.a%save_all/=0
        end associate
    end function
end module
