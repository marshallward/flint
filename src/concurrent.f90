! J3/24-007 R1125-R1132. The same header belongs to DO CONCURRENT
! and both forms of FORALL. Keep expression spans for the expression
! reader and preserve locality names separately from value expressions.
module concurrent_syntax
    use declarations, only: span, spelling, keyword_length, group_end
    use expansion, only: semantic_source
    use type_selectors, only: type_selector, read_selector
    use syntax, only: statement
    use flint_statements, only: stmt_do, stmt_forall, stmt_forall_stmt
    implicit none
    private
    public :: concurrent_header, concurrent_control, locality_spec, read_concurrent

    type concurrent_control
        integer :: name=0
        type(span) :: lower,upper,step
    end type
    type locality_spec
        integer :: keyword=0,operation=0
        type(span) :: names
    end type
    type concurrent_header
        type(span) :: tokens,integer_spec,kind_expr,mask
        type(concurrent_control), allocatable :: controls(:)
        type(locality_spec), allocatable :: locality(:)
        logical :: complete=.false.
    end type
contains
    subroutine read_concurrent(v,s,item,h)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: s
        type(statement), intent(in) :: item
        type(concurrent_header), intent(out) :: h
        type(type_selector) :: params
        integer :: p,last,r,a,b,n,i,t,limit,clauses
        p=item%code+1
        last=v%stmt(s+1)
        select case(item%kind)
        case (stmt_do)
            if (p>last) return
            associate(label=>v%text(v%lo(p)+1:v%hi(p)))
                if (all(label>='0'.and.label<='9')) p=p+1
            end associate
            if (word(p)==',') p=p+1
            if (word(p)/='concurrent'.or.word(p+1)/='(') return
            p=p+1
        case (stmt_forall, stmt_forall_stmt)
            if (word(p)/='(') return
        case default
            return
        end select
        h%tokens%first=p
        r=group_end(v%text,v%lo,v%hi,p,last)
        h%tokens%last=r
        if (r==0) return
        p=p+1
        ! INTEGER itself can be the index name.
        if (word(p)=='integer'.and.word(p+1)/='=') then
            a=p
            p=p+1
            if (word(p)=='(') then
                b=group_end(v%text,v%lo,v%hi,p,r-1)
                if (b==0) return
                params = read_selector(v, a, b)
                if (.not. params%complete) return
                h%kind_expr = params%kind
                p=b+1
            end if
            if (word(p)/='::') return
            h%integer_spec=span(a,p-1)
            p=p+1
        end if
        ! Only a name followed by '=' at the start of a list element
        ! introduces a control. Skip nested calls and array sections.
        a=p
        n=0
        do while(a<r)
            if (word(a+1)/='=') exit
            n=n+1
            b=delimiter(a+2,r-1,comma_only=.true.)
            if (b==0.or.b==r-1) return
            a=b+1
        end do
        if (n==0) return
        allocate(h%controls(n))
        do i=1,n
            if (p+2>=r.or.word(p+1)/='=') return
            if (v%hash(p)==0) return
            associate(c=>h%controls(i))
                c%name=p
                p=p+2
                b=delimiter(p,r-1)
                if (b<=p.or.word(b)/=':') return
                c%lower=span(p,b-1)
                p=b+1
                b=delimiter(p,r-1)
                if (b<=p) return
                c%upper=span(p,b-1)
                if (word(b)==':') then
                    p=b+1
                    b=delimiter(p,r-1)
                    if (b<=p) return
                    c%step=span(p,b-1)
                end if
                if (b<r.and.word(b)/=',') return
                p=b+1
            end associate
        end do
        if (p<r) then
            if (delimiter(p,r-1)/=r) return
            h%mask=span(p,r-1)
        end if
        limit=last
        if (item%kind == stmt_forall_stmt) limit = item%action - 1
        if (item%kind /= stmt_do .and. limit /= r) return
        p=r+1
        clauses=0
        do while(p<=limit)
            if (word(p+1)/='(') return
            b=group_end(v%text,v%lo,v%hi,p+1,limit)
            if (b==0) return
            clauses=clauses+1
            p=b+1
        end do
        allocate(h%locality(clauses))
        p=r+1
        do i=1,clauses
            b=group_end(v%text,v%lo,v%hi,p+1,limit)
            a=p+2
            associate(l=>h%locality(i))
                l%keyword=p
                select case(word(p))
                case ('default')
                    if (b/=a+1.or.word(a)/='none') return
                    p=b+1
                    cycle
                case ('reduce')
                    if (word(a+1)/=':') return
                    select case(word(a))
                    case ('+','*','.and.','.or.','.eqv.','.neqv.')
                    case default
                        if (v%hash(a)==0) return
                    end select
                    l%operation=a
                    a=a+2
                case ('local','local_init','shared')
                case default
                    return
                end select
                if (a>=b.or.mod(b-a,2)==0) return
                do t=a,b-1,2
                    if (v%hash(t)==0) return
                    if (t+1<b.and.word(t+1)/=',') return
                end do
                l%names=span(a,b-1)
            end associate
            p=b+1
        end do
        h%complete=.true.
    contains
        function word(k) result(w)
            integer, intent(in) :: k
            character(keyword_length) :: w
            w=''
            if (k>0.and.k<=last) w=spelling(v%text,v%lo,v%hi,k)
        end function

        integer function delimiter(start,finish,comma_only) result(k)
            integer, intent(in) :: start,finish
            logical, optional, intent(in) :: comma_only
            k=start
            do while(k<=finish)
                select case(word(k))
                case (',')
                    return
                case (':','::','=')
                    if (.not.present(comma_only)) return
                    if (.not.comma_only) return
                case ('(','[','(/')
                    k=group_end(v%text,v%lo,v%hi,k,finish)
                    if (k==0) return
                end select
                k=k+1
            end do
        end function
    end subroutine
end module
