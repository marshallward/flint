! Expression spans in type selectors, declaration attributes and individual declarators.
module declaration_regions
    use semantic_views, only: semantic_source
    use syntax, only: statement
    use declarations, only: span, attr_dimension, attr_codimension, attr_rank, attr_bind
    use token_syntax, only: closing, token_word, next_field
    use type_selectors, only: type_selector, read_selector
    use procedure_headers, only: language_binding
    use region_model, only: region_list
    use flint_roles, only: role_bind_name, role_initializer, role_kind, role_length, role_rank, &
        role_type_parameter, role_type_source
    implicit none
    private
    public :: declaration_regions_for, prefix, binding, declaration_type, intrinsic_selector
contains
    subroutine binding(view,result,a,last)
        type(semantic_source), intent(in) :: view
        type(region_list), intent(inout) :: result
        integer, intent(in) :: a,last
        integer :: b
        type(span) :: name
        b=closing(view,a+1,last)
        if (.not. language_binding(view, a, b, name)) then
            call result%incomplete()
        else if (name%first /= 0) then
            call result%add(name%first, name%last, role_bind_name)
        end if
    end subroutine

    subroutine prefix(view,result,a,b)
        type(semantic_source), intent(in) :: view
        type(region_list), intent(inout) :: result
        integer, intent(in) :: a,b
        integer :: i,r
        i=a
        do while(i<b)
            if (token_word(view,i+1,b)=='(') then
                r=closing(view,i+1,b)
                if (r==0.or.r>b) then
                    call result%incomplete()
                    return
                end if
                select case(token_word(view,i,b))
                case ('character', 'integer', 'real', 'complex', 'logical')
                    call intrinsic_selector(view,result,i,r)
                case ('type','class','procedure')
                    if (token_word(view,i+3,b)=='('.and.closing(view,i+3,r-1)==r-1) call type_parameters(view,result,i+4,r-2)
                case ('classof','typeof')
                    call result%add(i+2,r-1,role_type_source)
                case default
                    call type_parameters(view,result,i+2,r-1)
                end select
                i=r
            end if
            i=i+1
        end do
    end subroutine

    subroutine intrinsic_selector(view,result,first,last,index_token,set_number)
        type(semantic_source), intent(in) :: view
        type(region_list), intent(inout) :: result
        integer, intent(in) :: first, last
        integer, optional, intent(in) :: index_token, set_number
        type(type_selector) :: params

        params = read_selector(view, first, last)
        if (.not. params%complete) then
            call result%incomplete()
            return
        end if
        ! KIND can precede LEN. Emit expressions in source order.
        associate (k => params%kind, l => params%length)
            if (k%first > 0 .and. k%first < l%first) call result%add(k%first,k%last,role_kind,index_token,set_number)
            if (l%first > 0) then
                select case (token_word(view,l%first,last))
                case ('*',':')
                case default
                    call result%add(l%first,l%last,role_length,index_token,set_number)
                end select
            end if
            if (k%first > l%first) call result%add(k%first,k%last,role_kind,index_token,set_number)
        end associate
    end subroutine intrinsic_selector

    subroutine length_spec(view,result,a,b)
        type(semantic_source), intent(in) :: view
        type(region_list), intent(inout) :: result
        integer, intent(in) :: a,b
        if (token_word(view,a,b)=='('.and.closing(view,a,b)==b) then
            if (token_word(view,a+1,b)/='*') call result%add(a+1,b-1,role_length)
        else
            call result%add(a,b,role_length)
        end if
    end subroutine

    subroutine declaration_type(view,result,spec)
        type(semantic_source), intent(in) :: view
        type(region_list), intent(inout) :: result
        type(span), intent(in) :: spec
        integer :: a, b

        a = spec%first
        b = spec%last
        if (b <= a) return
        select case (token_word(view,a,b))
        case ('typeof', 'classof')
            call result%add(a+2, b-1, role_type_source)
        case ('type', 'class', 'procedure')
            if (b > a + 3) call prefix(view,result,a,b)
        case ('double')
            if (b > a + 1) call result%incomplete()
        case default
            if (token_word(view,a+1,b) == '(') then
                call intrinsic_selector(view,result,a,b)
            else if (token_word(view,a,b) == 'character') then
                call length_spec(view,result,a+2,b)
            end if
        end select
    end subroutine declaration_type

    subroutine declaration_regions_for(view,result,item)
        type(semantic_source), intent(in) :: view
        type(region_list), intent(inout) :: result
        type(statement), intent(in) :: item
        integer :: i, a
        type(span) :: shape, coshape, length
        associate(d=>item%decl)
            call declaration_type(view,result,d%spec)
            do i=1,size(d%attributes)
                a=d%attributes(i)%first
                select case (d%attributes(i)%kind)
                case (attr_dimension)
                    call result%bounds(view,a+1, d%attributes(i)%last)
                case (attr_codimension)
                    call result%cobounds(view,a+1,d%attributes(i)%last)
                case (attr_rank)
                    call result%add(a+2,d%attributes(i)%last-1,role_rank)
                case (attr_bind)
                    call binding(view,result,a,d%attributes(i)%last)
                end select
            end do
            do i=1,size(d%entities)
                associate(e=>d%entities(i))
                    shape = e%shape()
                    coshape = e%coshape()
                    length = e%length_spec()
                    if (shape%first /= 0) call result%bounds(view,shape%first, shape%last)
                    if (coshape%first /= 0) call result%cobounds(view,coshape%first, coshape%last)
                    if (length%first /= 0) call length_spec(view,result,length%first, length%last)
                    if (e%initialization%first>0) then
                        call result%add(e%initialization%first+1,e%initialization%last,role_initializer)
                    end if
                end associate
            end do
        end associate
    end subroutine

    subroutine type_parameters(view,result,first,last)
        type(semantic_source), intent(in) :: view
        type(region_list), intent(inout) :: result
        integer, intent(in) :: first,last
        type(span) :: field
        integer :: cursor,value

        cursor = first
        do while (next_field(view,cursor,last,field))
            value = field%first
            if (token_word(view,value+1,field%last) == '=') value = value+2
            if (token_word(view,value,last) == 'character' .and. token_word(view,value+1,last) == '(' .and. &
                token_word(view,field%last-1,last) == ':') then
                ! Nonstandard container type arguments in LFortran.
                call result%incomplete()
            else
                select case (token_word(view,value,last))
                case ('*',':')
                case default
                    call result%add(value,field%last,role_type_parameter)
                end select
            end if
        end do
        if (cursor /= 0) call result%incomplete()
    end subroutine
end module declaration_regions
