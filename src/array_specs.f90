! A written dimension is not necessarily one axis: a single pair of
! vector bounds can specify several axes (F2023 R818, R821 and R933).
module array_specs
    use semantic_views, only: semantic_source
    use declarations, only: span, spelling, group_end
    use expressions, only: expression_tree, read_expression, array_node, group_node, type_spec_node, &
                           literal_node, positive, negative, parse_complete
    use flint_lexical, only: lexical_form, describe_atom, integer_rule
    implicit none
    private
    public :: array_spec, dimension_spec, read_array_spec, array_spec_rank, literal_extents
    public :: element_count, literal_bound, sequence_size
    public :: bounds_rank, constructor_extent
    integer, parameter, public :: ordinary_bound=-2
    type dimension_spec
        type(span) :: lower, upper
        integer :: colon = 0, star = 0, rule = 0
    end type
    type array_spec
        type(span) :: tokens
        type(dimension_spec), allocatable :: dims(:)
        logical :: complete = .false.
        integer :: rule = 0, vector_rule = 0
    end type
contains
    subroutine read_array_spec(v, tokens, spec, deferred, allocation, pointer_bounds)
        type(semantic_source), intent(in) :: v
        type(span), intent(in) :: tokens
        type(array_spec), intent(out) :: spec
        logical, optional, intent(in) :: deferred, allocation, pointer_bounds
        call scan(v, tokens, spec, deferred, allocation, pointer_bounds)
    end subroutine read_array_spec

    integer function array_spec_rank(v, tokens, rule, candidate,axes) result(rank)
        type(dimension_spec), optional, intent(out) :: axes(:)
        type(semantic_source), intent(in) :: v
        type(span), intent(in) :: tokens
        integer, optional, intent(out) :: rule
        type(dimension_spec), optional, intent(out) :: candidate
        type(array_spec) :: spec

        call scan(v, tokens, spec, rank=rank,candidate=candidate,axes=axes)
        if (present(rule)) rule=merge(spec%rule,0,spec%complete)
    end function array_spec_rank

    ! 8.5.8.2(3): a scalar bound applies along every axis. A vector
    ! supplies one bound per axis. Read values only on an extent inquiry.
    logical function bound_values(v,tokens,values) result(known)
        type(semantic_source), intent(in) :: v
        type(span), intent(in) :: tokens
        integer, intent(out) :: values(:)
        type(expression_tree) :: tree
        integer :: i,item,x
        known=.false.
        if (tokens%first<=0) return
        if (literal_bound(v,tokens,x)) then
            values=x
            known=.true.
            return
        end if
        if (tokens%last<=tokens%first+1) return
        call read_expression(v,tokens,tree)
        if (tree%status/=parse_complete.or.tree%root==0) return
        if (tree%nodes(tree%root)%kind/=array_node) return
        item=tree%nodes(tree%root)%child
        i=0
        do while(item/=0)
            if (tree%nodes(item)%kind==type_spec_node) then
                if (spelling(v%text,v%lo,v%hi,tree%nodes(item)%first)/='integer') return
                item=tree%nodes(item)%next
                cycle
            end if
            if (i==size(values)) return
            if (.not.literal_bound(v,span(tree%nodes(item)%first,tree%nodes(item)%last),x)) return
            i=i+1
            values(i)=x
            item=tree%nodes(item)%next
        end do
        known=i==size(values)
    end function

    ! Use the rank-only scan to avoid allocating a dimension list for
    ! conformance checks. A negative extent means insufficient evidence.
    subroutine literal_extents(v,tokens,extents,lower,upper_vector,lower_vector)
        type(semantic_source), intent(in) :: v
        type(span), intent(in) :: tokens
        integer, intent(out) :: extents(:)
        integer, optional, intent(out) :: lower(size(extents))
        type(span), optional, intent(in) :: upper_vector,lower_vector
        type(array_spec) :: spec
        integer :: rank,low(15),high(15),n
        extents=-1
        if (present(upper_vector)) then
            if (upper_vector%first/=0) then
                n=size(extents)
                if (n>size(low)) return
                low(:n)=1
                if (present(lower_vector)) then
                    if (lower_vector%first/=0) then
                        if (.not.bound_values(v,lower_vector,low(:n))) return
                    end if
                end if
                if (.not.bound_values(v,upper_vector,high(:n))) return
                extents=max(0,high(:n)-low(:n)+1)
                if (present(lower)) lower=low(:n)
                return
            end if
        end if
        call scan(v,tokens,spec,rank=rank,extents=extents,lower=lower)
        if (rank/=size(extents)) extents=-1
    end subroutine

    ! Total size, or the remaining sequence starting at a particular
    ! element. The first subscript varies fastest (15.5.2.12).
    integer function element_count(v,tokens,rank,indices,upper_vector,lower_vector) result(n)
        type(semantic_source), intent(in) :: v
        type(span), intent(in) :: tokens
        integer, intent(in) :: rank
        integer, optional, intent(in) :: indices(:)
        type(span), optional, intent(in) :: upper_vector,lower_vector
        integer :: extents(15),lower(15)
        n=-1
        if (rank<1.or.rank>size(extents).or.tokens%first==0) return
        call literal_extents(v,tokens,extents(:rank),lower(:rank),upper_vector,lower_vector)
        n=sequence_size(rank,extents,lower,indices)
    end function

    integer function sequence_size(rank,extents,lower,indices) result(n)
        integer, intent(in) :: rank,extents(:),lower(:)
        integer, optional, intent(in) :: indices(:)
        integer :: i,offset,stride
        n=-1
        if (rank<1.or.rank>size(extents).or.rank>size(lower)) return
        if (present(indices)) then
            if (size(indices)/=rank) return
        else if (any(extents(:rank)==0)) then
            n=0
            return
        end if
        stride=1
        offset=0
        do i=1,rank
            if (extents(i)<=0) return
            if (stride>huge(n)/extents(i)) return
            if (present(indices)) then
                if (indices(i)<lower(i).or.indices(i)>=lower(i)+extents(i)) return
                offset=offset+(indices(i)-lower(i))*stride
            end if
            stride=stride*extents(i)
        end do
        n=stride-offset
    end function

    integer function literal_extent(v,d,low) result(n)
        type(semantic_source), intent(in) :: v
        type(dimension_spec), intent(in) :: d
        integer, intent(out) :: low
        integer :: high
        n=-1
        low=1
        if (d%upper%first==0) return
        if (d%lower%first/=0) then
            if (.not.literal_bound(v,d%lower,low)) return
        end if
        if (.not.literal_bound(v,d%upper,high)) return
        n=max(0,high-low+1)
    end function

    logical function literal_bound(v,tokens,value) result(known)
        type(semantic_source), intent(in) :: v
        type(span), intent(in) :: tokens
        integer, intent(out) :: value
        type(lexical_form) :: form
        integer :: t,sign,offset
        known=.false.
        t=tokens%first
        sign=1
        if (tokens%last==t+1) then
            select case(spelling(v%text,v%lo,v%hi,t))
            case('-')
                sign=-1
            case('+')
            case default
                return
            end select
            t=t+1
        end if
        if (tokens%last/=t) return
        call describe_atom(v%text,v%lo,v%hi,t,t,form)
        if (form%rule/=integer_rule.or.form%constraint/=0) return
        offset=v%lo(form%body%token)
        value=0
        do t=offset+form%body%first,offset+form%body%last
            ! Leave room for the difference of two signed bounds.
            if (value>(huge(value)/2-10)/10) return
            value=10*value+iachar(v%text(t))-iachar('0')
        end do
        value=sign*value
        known=.true.
    end function

    ! Rank inquiries need only the current dimension and list summary.
    ! Materialize the ordered spans only for structural inquiries.
    subroutine scan(v, tokens, spec, deferred, allocation, pointer_bounds, rank, extents, lower,candidate,axes)
        type(dimension_spec), optional, intent(out) :: axes(:)
        type(semantic_source), intent(in) :: v
        type(span), intent(in) :: tokens
        type(array_spec), intent(out) :: spec
        logical, optional, intent(in) :: deferred, allocation, pointer_bounds
        integer, optional, intent(out) :: rank
        integer, optional, intent(inout) :: extents(:)
        integer, optional, intent(out) :: lower(:)
        type(dimension_spec), optional, intent(out) :: candidate
        integer :: low
        type(dimension_spec), allocatable :: dims(:), more(:)
        type(dimension_spec) :: d
        integer :: a, b, i, left, n, colon, stars, open_ends, first_rule
        logical :: alloc, ptr, def
        if (present(rank)) rank = -1
        alloc = .false.
        ptr = .false.
        def = .false.
        if (present(allocation)) alloc = allocation
        if (present(pointer_bounds)) ptr = pointer_bounds
        if (present(deferred)) def = deferred
        a = tokens%first
        b = tokens%last
        spec%tokens = tokens
        if (a < 1 .or. b > size(v%lo) .or. b <= a + 1) return
        if (word(a) /= '(' .or. word(b) /= ')') return
        if ((b == a + 2 .and. word(a+1) == '..') .or. (b == a + 3 .and. word(a+1) == '.' .and. word(b-1) == '.')) then
            if (alloc .or. ptr) return
            spec%rule = 827
            if (.not. present(rank)) allocate(spec%dims(0))
            spec%complete = .true.
            return
        end if
        n = 0
        stars = 0
        open_ends = 0
        left = a + 1
        i = left
        colon = 0
        do while(i <= b)
            select case(word(i))
            case ('(','[','(/')
                i = group_end(v%text, v%lo, v%hi, i, b-1)
                if (i == 0) return
            case (']','/)','::')
                return
            case (':')
                if (colon /= 0) return
                colon = i
            case (',',')')
                if (i == left .or. (i < b .and. word(i) == ')')) return
                d = dimension(left, i-1, colon)
                if (d%rule == 0) return
                if (d%star /= 0) then
                    stars = stars + 1
                else if (d%upper%first == 0) then
                    open_ends = open_ends + 1
                end if
                n = n + 1
                if (present(axes)) then
                    if (n<=size(axes)) axes(n)=d
                end if
                if (present(extents)) then
                    if (n<=size(extents)) then
                        extents(n)=literal_extent(v,d,low)
                        if (present(lower).and.extents(n)>=0) lower(n)=low
                    end if
                end if
                if (n == 1) then
                    first_rule = d%rule
                    ! A single dimension is already available in d.
                    if (i < b .and. .not. present(rank)) allocate(dims(4))
                end if
                if (allocated(dims)) then
                    if (n > size(dims)) then
                        allocate(more(2 * size(dims)))
                        more(:n-1) = dims
                        call move_alloc(more, dims)
                    end if
                    dims(n) = d
                end if
                left = i + 1
                colon = 0
            end select
            i = i + 1
        end do
        if (n == 0) return
        if (open_ends /= 0 .and. open_ends /= n) return
        spec%rule = first_rule
        if (stars > 0) then
            if (n == 1) then
                spec%rule = 825
            else if (stars == n) then
                spec%rule = 826
            else if (stars == 1 .and. d%star /= 0) then
                spec%rule = 824
            else
                return
            end if
        else if (n == 1 .and. .not. ptr) then
            if (spec%rule == 815) spec%vector_rule = 818
            if (spec%rule == 820 .and. d%lower%first /= 0) spec%vector_rule = 821
            if (alloc) spec%vector_rule = 933
        end if
        if (present(rank)) then
            rank = n
            if (spec%vector_rule /= 0) then
                if (present(candidate)) candidate=d
                rank = bounds_rank(v, d)
            end if
        else if (n == 1) then
            spec%dims = [d]
        else
            spec%dims = dims(:n)
        end if
        spec%complete = .true.
    contains
        function dimension(first, last, separator) result(axis)
            integer, intent(in) :: first, last, separator
            type(dimension_spec) :: axis
            integer :: upper

            axis%colon = separator
            upper = first
            if (separator /= 0) then
                if (separator > first) axis%lower = span(first, separator-1)
                upper = separator + 1
            end if
            if (ptr .and. axis%lower%first == 0) return
            if (upper > last) then
                if (alloc .or. (def .and. axis%lower%first /= 0)) return
                axis%rule = merge(1036, 820, ptr)
                if (def) axis%rule = 822
            else if (separator == first) then
                return
            else if (upper == last .and. word(upper) == '*') then
                if (alloc .or. ptr) return
                axis%star = upper
                axis%rule = 823
            else
                axis%upper = span(upper, last)
                axis%rule = 815
                if (alloc) axis%rule = 935
                if (ptr) axis%rule = 1037
            end if
        end function dimension

        function word(t) result(w)
            integer, intent(in) :: t
            character(16) :: w
            w = spelling(v%text, v%lo, v%hi, t)
        end function
    end subroutine scan

    ! R818 allows either or both bounds to be vectors. R821 has only a
    ! lower bound. Zero is a genuine vector size, hence a scalar entity.
    integer function bounds_rank(v, d, sizes) result(rank)
        type(semantic_source), intent(in) :: v
        type(dimension_spec), intent(in) :: d
        integer :: lower, upper
        integer, optional, intent(in) :: sizes(2)
        integer, parameter :: ordinary = ordinary_bound

        lower=ordinary
        upper=ordinary
        if (present(sizes)) then
            lower=sizes(1)
            upper=sizes(2)
        end if
        if (lower==ordinary) lower = vector_size(d%lower)
        if (upper==ordinary) upper = vector_size(d%upper)
        if (lower == ordinary .and. upper == ordinary) then
            rank = 1
        else if (lower == ordinary) then
            rank = upper
        else if (upper == ordinary .or. lower == upper) then
            rank = lower
        else
            rank = -1
        end if
    contains
        integer function vector_size(bound) result(n)
            type(span), intent(in) :: bound
            integer :: t

            n = ordinary
            if (bound%first == 0) return
            ! Keep ordinary bounds off the expression allocation path.
            do t = bound%first, bound%last
                select case (spelling(v%text, v%lo, v%hi, t))
                case ('(', '+', '-')
                    cycle
                case ('[', '(/')
                    exit
                case default
                    return
                end select
            end do
            if (t > bound%last) return
            n=constructor_extent(v,bound)
        end function vector_size
    end function bounds_rank

    integer function constructor_extent(v,bound) result(n)
        type(semantic_source), intent(in) :: v
        type(span), intent(in) :: bound
        type(expression_tree) :: tree
        integer :: root
        n=-1
        call read_expression(v,bound,tree)
        root=tree%root
        if (root==0.or.tree%status/=parse_complete) return
        do while(wrapper(tree%nodes(root)%kind))
            root=tree%nodes(root)%child
        end do
        if (tree%nodes(root)%kind/=array_node) return
        n=constructor_size(v,tree,root)
    end function

    logical function wrapper(kind)
        integer, intent(in) :: kind
        wrapper = kind == group_node .or. kind == positive .or. kind == negative
    end function wrapper

    ! Count scalar integer literals, including nested constructors. A name,
    ! function or implied DO may contribute any number of elements.
    recursive integer function constructor_size(v, tree, root) result(n)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: root
        type(lexical_form) :: atom
        integer :: item, value, length, total

        n = -1
        total = 0
        item = tree%nodes(root)%child
        do while (item /= 0)
            value = item
            do while (wrapper(tree%nodes(value)%kind))
                value = tree%nodes(value)%child
            end do
            associate (node => tree%nodes(value))
                select case (node%kind)
                case (type_spec_node)
                    if (spelling(v%text, v%lo, v%hi, node%first) /= 'integer') return
                case (literal_node)
                    call describe_atom(v%text, v%lo, v%hi, node%first, node%last, atom)
                    if (atom%rule /= integer_rule) return
                    total = total + 1
                case (array_node)
                    length = constructor_size(v, tree, value)
                    if (length < 0) return
                    total = total + length
                case default
                    return
                end select
            end associate
            item = tree%nodes(item)%next
        end do
        n = total
    end function constructor_size
end module
