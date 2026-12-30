! Experimental textual lowering for one external numerical subroutine.
! See docs/hlfir.rst for the accepted subset and Flang version.
program hlfir
    use iso_fortran_env, only: error_unit
    use bulk_scanner, only: lower
    use flint_semantics, only: analysis_file, semantic_index, expression_tree, region_list, &
        reference_binding, type_fact, parse_complete, gfortran_model
    use flint_statements, only: stmt_subroutine, stmt_implicit, stmt_declaration, stmt_assignment, &
        stmt_do, stmt_end_construct, stmt_end
    use flint_roles, only: role_lhs, role_rhs, role_loop_variable, role_loop_start, role_loop_end
    use expressions, only: name_node, reference_node, group_node, add, subtract, multiply
    use declarations, only: attr_intent, span
    use declared_types, only: whole, floating
    implicit none
    type variable
        character(:), allocatable :: name, mode, bound, shape
        integer :: token=0, category=0, extent=0
    end type
    type(analysis_file), target :: file
    type(semantic_index), target :: idx
    type(region_list) :: regions
    type(expression_tree) :: tree
    type(reference_binding), allocatable :: refs(:)
    type(type_fact), allocatable :: facts(:)
    type(variable), allocatable :: args(:)
    character(:), allocatable :: path, proc, ir
    integer :: s, last, length, counter, limit, serial, assignments
    logical :: ok

    if (command_argument_count()/=1) error stop 'Usage: hlfir FILE.f90'
    call get_command_argument(1,length=length)
    allocate(character(length) :: path)
    call get_command_argument(1,path)
    call file%load(path,ok)
    if (.not.ok) error stop 'Cannot load source'
    s=0
    associate(text=>file%source%text)
        if (any(text=='#').or.any(text=='$')) call reject('preprocessing and directive markers are unsupported')
    end associate
    call idx%build(file,processor=gfortran_model)
    s=1
    last=idx%statement_count()
    counter=0
    limit=0
    serial=0
    assignments=0
    ir=''
    call interface_info()
    call emit_interface()
    if (counter/=0) call begin_loop()
    do while (s<last)
        if (idx%items(s)%kind/=stmt_assignment) call reject('expected assignment')
        call assignment()
        assignments=assignments+1
        s=s+1
    end do
    if (assignments==0) call reject('empty body')
    if (counter/=0) call emit('    }')
    call emit('    return')
    call emit('  }')
    call emit('}')
    ! Publish only a complete module. A rejected procedure produces no IR.
    write(*,'(a)',advance='no') ir
contains
    subroutine reject(why)
        character(*), intent(in) :: why
        write(error_unit,'(a,i0,2a)') 'hlfir: statement ',s,': ',why
        stop 1
    end subroutine

    function word(t) result(text)
        integer, intent(in) :: t
        character(:), allocatable :: text
        if (t<1.or.t>idx%token_count()) call reject('missing token')
        text=lower(idx%spelling(t))
    end function

    integer function argument(name) result(a)
        character(*), intent(in) :: name
        do a=1,size(args)
            if (.not.allocated(args(a)%name)) cycle
            if (args(a)%name==name) return
        end do
        a=0
    end function

    subroutine interface_info()
        integer :: a,b,t
        if (last<5) call reject('expected one external subroutine')
        if (idx%items(1)%kind/=stmt_subroutine.or.idx%items(1)%closing/=last.or. &
            idx%items(last)%kind/=stmt_end) call reject('expected one external subroutine')
        t=idx%context%stmt(2)
        if (idx%items(1)%name/=2.or.t<5.or.mod(t,2)==0) call reject('unsupported procedure header')
        if (word(1)/='subroutine') call reject('unsupported procedure prefix')
        if (word(3)/='(') call reject('expected argument list')
        if (word(t)/=')') call reject('unsupported procedure suffix')
        proc=word(2)
        allocate(args((t-3)/2))
        do a=1,size(args)
            t=2*a+2
            if (a>1) then
                if (word(t-1)/=',') call reject('expected simple dummy list')
            end if
            if (argument(word(t))/=0) call reject('duplicate dummy')
            args(a)%name=word(t)
        end do
        s=2
        if (idx%items(s)%kind/=stmt_implicit.or.idx%context%stmt(3)/=t+3) call reject('expected implicit none')
        if (word(t+3)/='none') call reject('expected implicit none')
        s=3
        do while (idx%items(s)%kind==stmt_declaration)
            call declaration()
            s=s+1
        end do
        do a=1,size(args)
            if (args(a)%token==0) call reject('undeclared dummy')
            if (.not.allocated(args(a)%bound)) cycle
            b=argument(args(a)%bound)
            if (b==0) call reject('extent must be a dummy')
            if (allocated(args(b)%bound).or.args(b)%category/=whole.or.args(b)%mode/='in') &
                call reject('extent must be an integer input scalar')
            args(a)%extent=b
        end do
    end subroutine

    subroutine declaration()
        integer :: a,j,t,category
        type(span) :: shape
        character(:), allocatable :: mode
        if (.not.allocated(idx%items(s)%decl)) call reject('incomplete declaration')
        associate(d=>idx%items(s)%decl)
            if (d%spec%first/=d%spec%last) call reject('only default kinds')
            select case(word(d%spec%first))
            case('integer')
                category=whole
            case('real')
                category=floating
            case default
                call reject('unsupported type')
            end select
            mode=''
            if (size(d%attributes)>0) then
                if (size(d%attributes)/=1.or.d%attributes(1)%kind/=attr_intent) call reject('only intent supported')
                mode=word(d%attributes(1)%first+2)
                if (mode/='in'.and.mode/='out'.and.mode/='inout') call reject('unsupported intent')
            end if
            do j=1,size(d%entities)
                associate(e=>d%entities(j))
                    t=e%tokens%first
                    a=argument(word(t))
                    shape=e%shape()
                    if (e%tokens%last/=max(t,shape%last)) call reject('unsupported entity suffix')
                    if (a==0) then
                        if (counter/=0.or.mode/=''.or.category/=whole.or.shape%first/=0) &
                            call reject('only a local integer loop counter is supported')
                        counter=t
                        cycle
                    end if
                    if (args(a)%token/=0.or.mode=='') call reject('declare each dummy once with intent')
                    args(a)%mode=mode
                    args(a)%token=t
                    args(a)%category=category
                    if (shape%first/=0) then
                        if (shape%last/=t+3) call reject('expected rank-one explicit shape')
                        args(a)%bound=word(t+2)
                    end if
                end associate
            end do
        end associate
    end subroutine

    function number(i) result(text)
        integer, intent(in) :: i
        character(:), allocatable :: text
        character(32) :: buf
        write(buf,'(i0)') i
        text=trim(buf)
    end function

    function scalar(category) result(ty)
        integer, intent(in) :: category
        character(3) :: ty
        if (category/=whole.and.category/=floating) call reject('unsupported scalar type')
        ty=merge('i32','f32',category==whole)
    end function

    function storage(a) result(ty)
        integer, intent(in) :: a
        character(:), allocatable :: ty
        ty=scalar(args(a)%category)
        if (args(a)%extent/=0) ty='!fir.array<?x'//ty//'>'
    end function

    subroutine emit(line)
        character(*), intent(in) :: line
        ir=ir//line//new_line('a')
    end subroutine

    function value(op) result(id)
        character(*), intent(in) :: op
        character(:), allocatable :: id
        serial=serial+1
        id='%v'//number(serial)
        call emit('    '//id//' = '//op)
    end function

    subroutine emit_interface()
        character(:), allocatable :: header,ref,base,shape,extra,extent,n,id
        integer :: a,rank
        call emit('module attributes {llvm.target_triple = "x86_64-pc-linux-gnu"} {')
        header='  func.func @_QP'//proc//'('
        do a=1,size(args)
            if (a>1) header=header//', '
            header=header//'%arg'//number(a)//': !fir.ref<'//storage(a)//'>'
        end do
        call emit(header//') {')
        call emit('    %scope = fir.dummy_scope : !fir.dscope')
        ! Declare scalars first: a shape can depend on a later argument.
        do rank=0,1
            do a=1,size(args)
                if ((rank==1).neqv.(args(a)%extent/=0)) cycle
                id=number(a)
                ref='!fir.ref<'//storage(a)//'>'
                base=ref
                shape=''
                extra=''
                if (rank==1) then
                    n=value('fir.load %d'//number(args(a)%extent)//'#0 : !fir.ref<i32>')
                    extent=value('fir.convert '//n//' : (i32) -> index')
                    n=value('arith.constant 0 : index')
                    extent=value('arith.maxsi '//extent//', '//n//' : index')
                    shape=value('fir.shape '//extent//' : (index) -> !fir.shape<1>')
                    args(a)%shape=shape
                    shape='('//shape//')'
                    extra=', !fir.shape<1>'
                    base='!fir.box<'//storage(a)//'>'
                end if
                call emit('    %d'//id//':2 = hlfir.declare %arg'//id//shape//' dummy_scope %scope '// &
                    '{fortran_attrs = #fir.var_attrs<intent_'//args(a)%mode//'>, uniq_name = "_QF'//proc//'E'// &
                    args(a)%name//'"} : ('//ref//extra//', !fir.dscope) -> ('//base//', '//ref//')')
            end do
        end do
    end subroutine

    subroutine parse(k,role)
        integer, intent(in) :: k,role
        associate(r=>regions%items(k))
            if (r%role/=role) call reject('unexpected expression role')
            call idx%parse(s,r,tree)
            if (tree%status/=parse_complete.or.tree%root==0) call reject('incomplete expression')
            call idx%bind(s,tree,refs)
            call idx%infer(s,r,tree,facts,refs,resolve_data=.true.)
        end associate
    end subroutine

    integer function binding(node) result(a)
        integer, intent(in) :: node
        do a=1,size(args)
            if (args(a)%token==refs(node)%declaration_token) return
        end do
        call reject('expected a dummy argument')
    end function

    subroutine begin_loop()
        character(:), allocatable :: n
        if (idx%items(s)%kind/=stmt_do.or.idx%items(s)%closing/=last-1.or. &
            idx%items(last-1)%kind/=stmt_end_construct) call reject('expected one counted loop')
        call idx%regions(s,regions,access=.true.)
        if (.not.regions%complete().or.regions%count/=3) call reject('expected do i=1,n')
        call parse(1,role_loop_variable)
        if (refs(tree%root)%declaration_token/=counter) call reject('expected local loop counter')
        call parse(2,role_loop_start)
        if (tree%count/=1) call reject('expected lower bound 1')
        if (word(tree%nodes(tree%root)%token)/='1') call reject('expected lower bound 1')
        call parse(3,role_loop_end)
        if (tree%nodes(tree%root)%kind/=name_node) call reject('expected scalar upper bound')
        limit=binding(tree%root)
        if (args(limit)%category/=whole.or.args(limit)%extent/=0.or.args(limit)%mode/='in') &
            call reject('expected integer input bound')
        n=value('fir.load %d'//number(limit)//'#0 : !fir.ref<i32>')
        n=value('fir.convert '//n//' : (i32) -> index')
        call emit('    %one = arith.constant 1 : index')
        ! The local counter is used only as a subscript and dies at END DO.
        call emit('    fir.do_loop %i = %one to '//n//' step %one {')
        s=s+1
        last=last-1
    end subroutine

    function element(a) result(id)
        integer, intent(in) :: a
        character(:), allocatable :: id
        id=value('hlfir.designate %d'//number(a)//'#0 (%i) : (!fir.box<'//storage(a)//'>, index) -> !fir.ref<'// &
            scalar(args(a)%category)//'>')
    end function

    function address(node,writing) result(id)
        integer, intent(in) :: node
        logical, intent(in) :: writing
        character(:), allocatable :: id
        integer :: a,c
        select case(tree%nodes(node)%kind)
        case(name_node)
            a=binding(node)
            if (args(a)%extent/=0) call reject('whole array')
            id='%d'//number(a)//'#0'
        case(reference_node)
            c=tree%nodes(node)%child
            if (tree%nodes(c)%kind/=name_node.or.counter==0) call reject('expected array element')
            a=binding(node)
            c=tree%nodes(c)%next
            if (c==0.or.args(a)%extent/=limit) call reject('array extent must match loop limit')
            if (tree%nodes(c)%kind/=name_node.or.tree%nodes(c)%next/=0.or. &
                refs(c)%declaration_token/=counter) call reject('expected loop index')
            id=element(a)
        case default
            call reject('unsupported designator')
        end select
        if (writing.and.args(a)%mode=='in') call reject('write to intent(in)')
        if (.not.writing.and.args(a)%mode=='out') call reject('read of intent(out)')
        if (facts(node)%category/=args(a)%category) call reject('inconsistent binding')
    end function

    recursive function expression(node,category,extent) result(id)
        integer, intent(in) :: node,category,extent
        character(:), allocatable :: id,left,right,op
        integer :: c,a
        if (facts(node)%category/=category.or.facts(node)%rank/=merge(1,0,extent/=0).or.facts(node)%kind_value/=4) &
            call reject('expected same-type arithmetic with matching ranks')
        c=tree%nodes(node)%child
        select case(tree%nodes(node)%kind)
        case(name_node,reference_node)
            if (extent==0) then
                left=address(node,.false.)
            else
                if (tree%nodes(node)%kind/=name_node) call reject('expected whole array')
                a=binding(node)
                if (args(a)%extent/=extent.or.args(a)%mode=='out') call reject('expected conforming array input')
                left=element(a)
            end if
            id=value('fir.load '//left//' : !fir.ref<'//scalar(category)//'>')
        case(group_node)
            id=expression(c,category,extent)
        case(add,subtract,multiply)
            select case(tree%nodes(node)%kind)
            case(add)
                op='add'
            case(subtract)
                op='sub'
            case(multiply)
                op='mul'
            end select
            left=expression(c,category,extent)
            right=expression(tree%nodes(c)%next,category,extent)
            id=value('arith.'//op//merge('i','f',category==whole)//' '//left//', '//right//' : '//scalar(category))
        case default
            call reject('unsupported expression')
        end select
    end function

    ! Preserve the whole RHS as an array value. Flang owns the decision
    ! to allocate a temporary or fuse its evaluation with the assignment.
    subroutine array_assignment(category)
        integer, intent(in) :: category
        character(:), allocatable :: ty,rhs,expr,result
        integer :: a
        if (counter/=0.or.tree%nodes(tree%root)%kind/=name_node) call reject('expected whole array outside loop')
        a=binding(tree%root)
        if (args(a)%extent==0.or.args(a)%mode=='in') call reject('expected writable array')
        call parse(2,role_rhs)
        ty=scalar(category)
        expr='!hlfir.expr<?x'//ty//'>'
        result=value('hlfir.elemental '//args(a)%shape//' unordered : (!fir.shape<1>) -> '//expr//' {')
        call emit('    ^bb0(%i: index):')
        rhs=expression(tree%root,category,args(a)%extent)
        call emit('      hlfir.yield_element '//rhs//' : '//ty)
        call emit('    }')
        call emit('    hlfir.assign '//result//' to %d'//number(a)//'#0 : '//expr//', !fir.box<'//storage(a)//'>')
        call emit('    hlfir.destroy '//result//' : '//expr)
    end subroutine

    subroutine assignment()
        character(:), allocatable :: lhs,rhs,ty
        integer :: category
        call idx%regions(s,regions,access=.true.)
        if (.not.regions%complete().or.regions%count/=2) call reject('unsupported assignment')
        call parse(1,role_lhs)
        category=facts(tree%root)%category
        if (facts(tree%root)%kind_value/=4) call reject('expected default kind')
        if (facts(tree%root)%rank==1) then
            call array_assignment(category)
            return
        end if
        if (facts(tree%root)%rank/=0) call reject('expected scalar target')
        lhs=address(tree%root,.true.)
        call parse(2,role_rhs)
        rhs=expression(tree%root,category,0)
        ty=scalar(category)
        call emit('    hlfir.assign '//rhs//' to '//lhs//' : '//ty//', !fir.ref<'//ty//'>')
    end subroutine
end program
