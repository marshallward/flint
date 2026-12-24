! Statement form storage and checked insertion of primary token spans.
module form_model
    use semantic_views, only: semantic_source
    use declarations, only: span
    use token_syntax, only: next_field
    use scope_syntax, only: construct_link
    use control_syntax, only: implied_do_spec, read_implied_do
    implicit none
    private
    public :: statement_form, syntax_part, append_part, implied_parts

    type syntax_part
        character(16) :: role=''
        integer :: rule=0
        type(span) :: tokens,value
    end type
    type statement_form
        integer :: rule=0,count=0
        logical :: complete=.false.
        type(construct_link) :: link
        type(syntax_part), allocatable :: parts(:)
    end type
contains
    subroutine append_part(f,a,b,ok,role,id,first,last,x,y)
        type(statement_form), intent(inout) :: f
        integer, intent(in) :: a,b
        logical, intent(inout) :: ok
        character(*), intent(in) :: role
        integer, intent(in) :: id,first,last
        integer, optional, intent(in) :: x,y
        type(syntax_part), allocatable :: more(:)
        if (first<a.or.last>b.or.last<first) then
            ok=.false.
            return
        end if
        if (.not.allocated(f%parts)) allocate(f%parts(4))
        if (f%count==size(f%parts)) then
            allocate(more(2*f%count))
            more(:f%count)=f%parts
            call move_alloc(more,f%parts)
        end if
        f%count=f%count+1
        f%parts(f%count)=syntax_part(role,id,span(first,last),span())
        if (present(x).and.present(y)) then
            if (x<first.or.y>last.or.x>y) then
                ok=.false.
            else
                f%parts(f%count)%value=span(x,y)
            end if
        end if
    end subroutine

    recursive subroutine implied_parts(v,f,a,b,ok,field,data,depth)
        type(semantic_source), intent(in) :: v
        type(statement_form), intent(inout) :: f
        integer, intent(in) :: a,b
        logical, intent(inout) :: ok
        type(span), intent(in) :: field
        logical, intent(in) :: data
        integer, intent(in) :: depth
        type(implied_do_spec) :: loop
        type(span) :: child
        logical :: complete
        integer :: cursor
        call read_implied_do(v,field,data,loop,complete)
        if (.not. complete) ok = .false.
        if (loop%variable == 0) return
        if (depth >= 64) then
            ok = .false.
            return
        end if
        call append_part(f,a,b,ok,'implied_do',merge(843,1218,data),field%first,field%last,loop%variable,loop%variable)
        cursor = loop%objects%first
        do while (next_field(v,cursor,loop%objects%last,child))
            call append_part(f,a,b,ok,'implied_object',merge(844,1219,data),child%first,child%last)
            call implied_parts(v,f,a,b,ok,child,data,depth+1)
        end do
        if (cursor /= 0) ok = .false.
    end subroutine
end module form_model
