! Read one expression from the expanded token stream. Node indices are
! local to the reusable tree; token indices always refer to the input view.
module expressions
    use declarations, only: span, spelling
    use expansion, only: semantic_source
    use syntax, only: statement
    use symbols, only: local_names, entity_ref, same_name, binding_map, binding_result, unbound, data_binding, &
                       procedure_binding, intrinsic_binding, indirect_binding, type_binding
    implicit none
    private
    public :: expression_tree, expression_node, read_expression, bind_references, node_label
    integer, parameter, public :: conditional_node=34, absent_node=35
    public :: association_name, association_at
    public :: name_node, literal_node, group_node, reference_node, component_node, keyword_node, triplet_node
    public :: array_node, complex_node, implied_do_node, control_node, type_spec_node, defined_unary, defined_binary
    public :: positive, negative, power, multiply, divide, add, subtract, concat, eq, ne, lt, le, gt, ge
    public :: logical_not, logical_and, logical_or, equivalent, inequivalent

    integer, parameter :: name_node=1, literal_node=2, group_node=3, reference_node=4, component_node=5, &
        keyword_node=6, triplet_node=7, array_node=8, complex_node=9, implied_do_node=10, &
        defined_unary=11, defined_binary=12, positive=13, negative=14, power=15, multiply=16, divide=17, &
        add=18, subtract=19, concat=20, eq=21, ne=22, lt=23, le=24, gt=25, ge=26, &
        logical_not=27, logical_and=28, logical_or=29, equivalent=30, inequivalent=31, control_node=32, type_spec_node=33
    character(16), parameter :: node_label(*)=[character(16):: &
        'name','literal','group','reference','component','keyword','triplet','array','complex','implied_do', &
        'defined_unary','defined_binary','pos','neg','pow','mul','div','add','sub','concat', &
        'eq','ne','lt','le','gt','ge','not','and','or','eqv','neqv','control','type_spec','conditional','absent']
    integer, parameter, public :: max_depth=128

    type association_name
        integer :: token, opening, closing
    end type
    type expression_node
        integer :: kind, first, last, token
        integer :: parent=0, child=0, next=0
        integer :: slot=0 ! Triplet operand: 1 lower, 2 upper, 3 stride.
        integer :: binding=unbound
    end type
    type expression_tree
        type(expression_node), allocatable :: nodes(:)
        integer :: root=0, count=0
        character(12) :: status='unsupported'
    end type
contains
    subroutine read_expression(v,region,tree,argument)
        type(semantic_source), intent(in) :: v
        type(span), intent(in) :: region
        type(expression_tree), intent(inout) :: tree
        logical, optional, intent(in) :: argument
        integer :: pos,last,root,n
        logical :: has_absent

        has_absent=.false.
        tree%count=0
        tree%root=0
        tree%status='unsupported'
        pos=region%first
        last=region%last
        if (pos<1.or.last<pos.or.last>size(v%lo)) return
        ! Each node accounts for at least one token (including :: for
        ! a type-spec). Reserve once, even for long lists.
        n=last-pos+1
        if (allocated(tree%nodes)) then
            if (size(tree%nodes)<n) deallocate(tree%nodes)
        end if
        if (.not.allocated(tree%nodes)) allocate(tree%nodes(max(16,2*n)))
        root=expression(1,1)
        if (root/=0.and.has_absent) then
            if (.not.valid_absences()) root=0
        end if
        if (root==0.or.pos/=last+1) then
            tree%count=0
            return
        end if
        tree%root=root
        tree%status='complete'
    contains
        ! R1526: only an entire actual argument can have an absent arm.
        ! Parent links become available once the enclosing expression is read.
        logical function valid_absences() result(ok)
            integer :: i,p
            ok=.false.
            do i=1,tree%count
                if (tree%nodes(i)%kind/=absent_node) cycle
                p=tree%nodes(tree%nodes(i)%parent)%parent
                if (p==0) then
                    if (.not.present(argument)) return
                    if (.not.argument) return
                else
                    if (tree%nodes(p)%kind/=reference_node.and.tree%nodes(p)%kind/=keyword_node) return
                end if
            end do
            ok=.true.
        end function

        function word(t) result(key)
            integer, intent(in) :: t
            character(16) :: key
            key=''
            if (t<=last) key=spelling(v%text,v%lo,v%hi,t)
        end function

        logical function named(t)
            integer, intent(in) :: t
            named=.false.
            if (t<=last) named=v%hash(t)/=0
        end function

        integer function node(kind,first,token) result(i)
            integer, intent(in) :: kind,first,token
            i=tree%count+1
            tree%count=i
            tree%nodes(i)=expression_node(kind,first,pos-1,token)
        end function

        subroutine attach(parent,child,tail)
            integer, intent(in) :: parent,child
            integer, intent(inout) :: tail
            if (tail==0) then
                tree%nodes(parent)%child=child
            else
                tree%nodes(tail)%next=child
            end if
            tree%nodes(child)%parent=parent
            tail=child
            tree%nodes(parent)%last=pos-1
        end subroutine

        integer function combine(kind,token,left,right) result(i)
            integer, intent(in) :: kind,token,left,right
            integer :: tail,first
            first=token
            if (left/=0) first=tree%nodes(left)%first
            i=node(kind,first,token)
            tail=0
            if (left/=0) call attach(i,left,tail)
            call attach(i,right,tail)
        end function

        ! J3/24-007 R1003-R1024. Higher levels bind more tightly.
        subroutine infix(t,op,level)
            integer, intent(in) :: t
            integer, intent(out) :: op,level
            op=0
            level=0
            select case(word(t))
            case ('**')
                op=power; level=10
            case ('*')
                op=multiply; level=9
            case ('/')
                op=divide; level=9
            case ('+')
                op=add; level=8
            case ('-')
                op=subtract; level=8
            case ('//')
                op=concat; level=7
            case ('.eq.','==')
                op=eq; level=6
            case ('.ne.','/=')
                op=ne; level=6
            case ('.lt.','<')
                op=lt; level=6
            case ('.le.','<=')
                op=le; level=6
            case ('.gt.','>')
                op=gt; level=6
            case ('.ge.','>=')
                op=ge; level=6
            case ('.and.')
                op=logical_and; level=4
            case ('.or.')
                op=logical_or; level=3
            case ('.eqv.')
                op=equivalent; level=2
            case ('.neqv.')
                op=inequivalent; level=2
            case ('.not.','.true.','.false.','.nil.')
                return
            case default
                if (v%hi(t)-v%lo(t)<3) return
                if (v%text(v%lo(t)+1)=='.'.and.v%text(v%hi(t))=='.') then
                    op=defined_binary; level=1
                end if
            end select
        end subroutine

        recursive integer function expression(minimum,depth) result(root)
            integer, intent(in) :: minimum,depth
            integer :: start,op,level,left,right,t
            logical :: compared
            root=0
            if (pos>last) return
            if (depth>max_depth) then
                tree%status='depth_limit'
                return
            end if
            start=pos
            call infix(pos,op,level)
            ! A sign applies to an entire multiplicative term. A defined
            ! unary operator applies to a primary, even before power.
            if (op==add.or.op==subtract) then
                if (minimum>8) return
                pos=pos+1
                right=expression(9,depth+1)
                if (right==0) return
                left=combine(merge(positive,negative,op==add),start,0,right)
            else if (word(pos)=='.not.') then
                if (minimum>5) return
                pos=pos+1
                right=expression(6,depth+1)
                if (right==0) return
                left=combine(logical_not,start,0,right)
            else if (op==defined_binary) then
                pos=pos+1
                right=primary(depth)
                if (right==0) return
                left=combine(defined_unary,start,0,right)
            else
                left=primary(depth)
                if (left==0) return
            end if
            compared=.false.
            do while(pos<=last)
                call infix(pos,op,level)
                if (level<minimum) exit
                if (level==6) then
                    if (compared) return
                    compared=.true.
                end if
                t=pos
                pos=pos+1
                right=expression(merge(level,level+1,op==power),depth+1)
                if (right==0) return
                left=combine(op,t,left,right)
            end do
            root=left
        end function

        recursive integer function primary(depth) result(root)
            integer, intent(in) :: depth
            integer :: t,left,right,part,tail
            character :: ch
            logical :: designator
            root=0
            if (pos>last) return
            t=pos
            ch=v%text(v%lo(t)+1)
            designator=.false.
            select case(word(t))
            case ('(')
                pos=pos+1
                left=expression(1,depth+1)
                if (left==0) return
                if (word(pos)=='?') then
                    root=conditional(t,left,depth)
                else if (word(pos)==',') then
                    if (.not.complex_part(left)) return
                    pos=pos+1
                    right=expression(1,depth+1)
                    if (right==0) return
                    if (.not.complex_part(right).or.word(pos)/=')') return
                    pos=pos+1
                    root=combine(complex_node,t,left,right)
                    tree%nodes(root)%first=t
                else if (word(pos)==')') then
                    pos=pos+1
                    root=combine(group_node,t,0,left)
                end if
                return
            case ('[','(/')
                root=constructor(depth)
                return
            case ('.true.','.false.')
                pos=pos+1
                if (pos<=last) then
                    if (v%text(v%lo(pos)+1)=='_') pos=pos+1
                end if
            case default
                pos=pos+1
                select case(ch)
                case ('0':'9', "'", '"')
                    continue
                case ('.')
                    if (v%hi(t)-v%lo(t)<2) return
                    ch=v%text(v%lo(t)+2)
                    if (ch<'0'.or.ch>'9') return
                case default
                    if (.not.named(t)) return
                    designator=.true.
                    ! A kind-prefixed string may start like an identifier.
                    ch=v%text(v%hi(t))
                    if (ch=="'".or.ch=='"') designator=.false.
                    select case(word(t))
                    case ('b','o','z')
                        if (pos<=last) then
                            ch=v%text(v%lo(pos)+1)
                            if (ch=="'".or.ch=='"') then
                                designator=.false.
                                pos=pos+1
                            end if
                        end if
                    end select
                end select
            end select
            left=node(merge(name_node,literal_node,designator),t,t)
            if (.not.designator) then
                root=left
                return
            end if
            if (word(pos)=='(') then
                left=reference(left,depth)
                if (left==0) return
            end if
            ! R911-R912: keep the parts in source order. Each part owns
            ! its own list. A final list can also supply actual arguments
            ! to a type-bound procedure (R1520, R1522).
            if (word(pos)=='%') then
                tail=0
                part=left
                left=node(component_node,tree%nodes(part)%first,pos)
                call attach(left,part,tail)
                do while(word(pos)=='%')
                    if (.not.named(pos+1)) return
                    pos=pos+2
                    part=node(name_node,pos-1,pos-1)
                    if (word(pos)=='(') then
                        part=reference(part,depth)
                        if (part==0) return
                    end if
                    call attach(left,part,tail)
                end do
            end if
            ! A further list, e.g. the substring in obj%names(i)(j:k),
            ! applies to the result of the entire designator.
            do while(word(pos)=='(')
                left=reference(left,depth)
                if (left==0) return
            end do
            root=left
        end function

        ! R1002/R1526: ordered test, value pairs and a final fallback.
        ! A long chain consumes no more stack than a single pair.
        recursive integer function conditional(first,test,depth) result(root)
            integer, intent(in) :: first,test,depth
            integer :: i,tail,part
            logical :: any_value,after_test
            root=0
            i=node(conditional_node,first,pos)
            tail=0
            call attach(i,test,tail)
            any_value=.false.
            after_test=.true.
            do
                pos=pos+1
                if (word(pos)=='.nil.') then
                    pos=pos+1
                    part=node(absent_node,pos-1,pos-1)
                    has_absent=.true.
                else
                    part=expression(1,depth+1)
                    if (part==0) return
                end if
                call attach(i,part,tail)
                if (.not.after_test.and.word(pos)=='?') then
                    if (tree%nodes(part)%kind==absent_node) return
                    after_test=.true.
                    cycle
                end if
                if (tree%nodes(part)%kind/=absent_node) any_value=.true.
                if (.not.after_test) exit
                if (word(pos)/=':') return
                after_test=.false.
            end do
            if (.not.any_value.or.word(pos)/=')') return
            tree%nodes(i)%last=pos
            pos=pos+1
            root=i
        end function

        logical function complex_part(i)
            integer, intent(in) :: i
            integer :: j
            character :: ch
            complex_part=.true.
            j=i
            select case(tree%nodes(i)%kind)
            case (name_node)
                return
            case (negative,positive)
                j=tree%nodes(i)%child
            end select
            ch=v%text(v%lo(tree%nodes(j)%first)+1)
            complex_part=tree%nodes(j)%kind==literal_node.and.(ch>='0'.and.ch<='9')
            if (ch=='.'.and.tree%nodes(j)%kind==literal_node) then
                ch=v%text(v%lo(tree%nodes(j)%first)+2)
                complex_part=ch>='0'.and.ch<='9'
            end if
        end function

        recursive integer function reference(base,depth) result(root)
            integer, intent(in) :: base,depth
            integer :: i,tail,arg,t
            root=0
            i=node(reference_node,tree%nodes(base)%first,pos)
            tail=0
            call attach(i,base,tail)
            pos=pos+1
            if (word(pos)/=')') then
                do
                    t=pos
                    if (named(t).and.word(t+1)=='=') then
                        pos=pos+2
                        arg=expression(1,depth+1)
                        if (arg==0) return
                        arg=combine(keyword_node,t,0,arg)
                    else
                        arg=selector(depth)
                        if (arg==0) return
                    end if
                    call attach(i,arg,tail)
                    if (word(pos)/=',') exit
                    pos=pos+1
                end do
            end if
            if (word(pos)/=')') return
            tree%nodes(i)%last=pos
            pos=pos+1
            root=i
        end function

        recursive integer function selector(depth) result(root)
            integer, intent(in) :: depth
            integer :: i,t,lower,upper,stride,tail,slot,part
            logical :: double_colon
            root=0
            t=pos
            lower=0
            upper=0
            stride=0
            if (word(pos)/=':'.and.word(pos)/='::') then
                lower=expression(1,depth+1)
                if (lower==0) return
                if (word(pos)/=':'.and.word(pos)/='::') then
                    root=lower
                    return
                end if
            end if
            i=node(triplet_node,t,pos)
            double_colon=word(pos)=='::'
            pos=pos+1
            if (.not.double_colon) then
                select case(word(pos))
                case (':',',',')')
                case default
                    upper=expression(1,depth+1)
                    if (upper==0) return
                end select
            end if
            if (double_colon.or.word(pos)==':') then
                if (.not.double_colon) pos=pos+1
                stride=expression(1,depth+1)
                if (stride==0) return
            end if
            tree%nodes(i)%last=pos-1
            tail=0
            do slot=1,3
                select case(slot)
                case (1)
                    part=lower
                case (2)
                    part=upper
                case (3)
                    part=stride
                end select
                if (part==0) cycle
                tree%nodes(part)%slot=slot
                call attach(i,part,tail)
            end do
            root=i
        end function

        ! Only an array constructor value can start an ac-implied-do.
        ! Look for the control at this level; ignore nested keyword lists.
        integer function control_start() result(control)
            integer :: t,level,start
            control=0
            if (word(pos)/='(') return
            level=0
            start=0
            do t=pos+1,last
                select case(word(t))
                case ('(','[','(/')
                    level=level+1
                case (')',']','/)')
                    if (level==0) return
                    level=level-1
                case (',')
                    if (level/=0) cycle
                    start=t+1
                    if (named(t+1).and.word(t+2)=='=') then
                        control=t+1
                        return
                    end if
                case ('::')
                    if (level/=0.or.start==0) cycle
                    if (word(start)=='integer'.and.named(t+1).and.word(t+2)=='=') then
                        control=start
                        return
                    end if
                end select
            end do
        end function

        recursive integer function array_value(depth) result(root)
            integer, intent(in) :: depth
            integer :: control,i,tail,part,j,k,link
            root=0
            if (depth>max_depth) then
                tree%status='depth_limit'
                return
            end if
            control=control_start()
            if (control==0) then
                root=expression(1,depth)
                return
            end if
            i=node(implied_do_node,pos,pos)
            tail=0
            pos=pos+1
            do
                part=array_value(depth+1)
                if (part==0.or.word(pos)/=',') return
                call attach(i,part,tail)
                pos=pos+1
                if (pos==control) exit
                if (pos>control) return
            end do
            link=0
            j=node(control_node,control,control)
            if (word(pos+1)/='=') then
                part=primary(depth+1)
                if (part==0.or.word(pos)/='::') return
                part=as_type_spec(part)
                if (part==0) return
                call attach(j,part,link)
                pos=pos+1
                tree%nodes(j)%token=pos
            end if
            if (.not.named(pos).or.word(pos+1)/='=') return
            pos=pos+2
            do k=1,3
                part=expression(1,depth+1)
                if (part==0) return
                call attach(j,part,link)
                if (k>=2.and.word(pos)==')') exit
                if (k==3.or.word(pos)/=',') return
                pos=pos+1
            end do
            call attach(i,j,tail)
            tree%nodes(i)%last=pos
            pos=pos+1
            root=i
        end function

        integer function as_type_spec(part) result(spec)
            integer, intent(in) :: part
            integer :: base
            spec=0
            select case(tree%nodes(part)%kind)
            case (name_node)
                spec=node(type_spec_node,tree%nodes(part)%first,tree%nodes(part)%first)
                base=0
                call attach(spec,part,base)
            case (reference_node)
                base=tree%nodes(part)%child
                if (tree%nodes(base)%kind/=name_node) return
                spec=part
                tree%nodes(spec)%kind=type_spec_node
                tree%nodes(spec)%token=tree%nodes(spec)%first
            end select
        end function

        recursive integer function constructor(depth) result(root)
            integer, intent(in) :: depth
            integer :: i,tail,part,spec
            character(2) :: close
            root=0
            close=merge('] ','/)',word(pos)=='[')
            i=node(array_node,pos,pos)
            tail=0
            pos=pos+1
            part=array_value(depth+1)
            if (part==0) return
            ! R778: the first name and optional parameters belong to a
            ! type-spec only when followed by the constructor's own ::.
            if (word(pos)=='::') then
                spec=as_type_spec(part)
                if (spec==0) return
                pos=pos+1
                call attach(i,spec,tail)
                part=0
                if (word(pos)/=close) then
                    part=array_value(depth+1)
                    if (part==0) return
                end if
            end if
            do while(part/=0)
                call attach(i,part,tail)
                if (word(pos)/=',') exit
                pos=pos+1
                part=array_value(depth+1)
                if (part==0) return
            end do
            if (word(pos)/=close) return
            tree%nodes(i)%last=pos
            pos=pos+1
            root=i
        end function
    end subroutine

    ! Associations are in opening order. Their selectors are outside the
    ! body, so even earlier names in the same header are invisible there.
    integer function association_at(v,t,scope,names,aliases) result(id)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: t,scope
        type(local_names), intent(in) :: names
        type(association_name), intent(in) :: aliases(:)
        type(entity_ref) :: ref
        integer :: k
        id=0
        do k=size(aliases),1,-1
            associate(a=>aliases(k))
                if (t<=v%stmt(a%opening+1).or.t>v%stmt(a%closing)) cycle
                if (.not.same_name(v%text,v%lo,v%hi,v%hash,t,a%token)) cycle
                ! A declaration in a nested BLOCK takes precedence. Bounds
                ! also exclude synthetic main scopes beyond the last statement.
                ref=names%find(v%text,v%lo,v%hi,v%hash,t,scope,host=.true.)
                if (ref%scope>a%opening.and.ref%scope<a%closing) return
                id=k
                return
            end associate
        end do
    end function

    ! Bind bare names with lists only. A component needs its base type;
    ! a local declaration of the same spelling is not evidence for it.
    subroutine bind_references(v,tree,st,scope,names,linked,aliases)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(inout) :: tree
        type(statement), intent(in) :: st(0:)
        integer, intent(in) :: scope
        type(local_names), intent(in) :: names
        type(binding_map), optional, intent(in) :: linked
        type(association_name), optional, intent(in) :: aliases(:)
        type(entity_ref) :: ref
        type(binding_result) :: answer
        integer :: i,base,t,j,parent
        logical :: covered
        if (tree%count==0) return
        tree%nodes(:tree%count)%binding=unbound
        if (present(linked)) then
            if (.not.linked%valid_for(v)) return
        end if
        do i=1,tree%count
            if (tree%nodes(i)%kind/=reference_node) cycle
            parent=tree%nodes(i)%parent
            if (parent/=0) then
                if (tree%nodes(parent)%kind==component_node.and.tree%nodes(parent)%child/=i) cycle
            end if
            base=tree%nodes(i)%child
            if (tree%nodes(base)%kind/=name_node) cycle
            t=tree%nodes(base)%token
            if (present(aliases)) then
                if (association_at(v,t,scope,names,aliases)/=0) then
                    tree%nodes(i)%binding=data_binding
                    cycle
                end if
            end if
            if (present(linked)) then
                call linked%at(t,answer,covered)
                if (covered) then
                    select case(answer%kind)
                    case (procedure_binding,intrinsic_binding,indirect_binding,data_binding,type_binding)
                        tree%nodes(i)%binding=answer%kind
                    end select
                    cycle
                end if
            end if
            ref=names%find(v%text,v%lo,v%hi,v%hash,t,scope,host=.false.)
            if (ref%statement==0) cycle
            if (ref%callable) then
                tree%nodes(i)%binding=procedure_binding
                cycle
            end if
            ! A scalar type declaration alone can also type an external.
            associate(d=>st(ref%statement)%decl)
                if (ref%name<d%entities(ref%entity)%tokens%last) then
                    if (spelling(v%text,v%lo,v%hi,ref%name+1)=='(') tree%nodes(i)%binding=data_binding
                end if
                do j=1,size(d%attributes)
                    if (spelling(v%text,v%lo,v%hi,d%attributes(j)%first)=='dimension') tree%nodes(i)%binding=data_binding
                end do
            end associate
        end do
    end subroutine
end module
