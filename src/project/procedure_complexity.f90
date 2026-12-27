! Syntactic decision counts over the same expanded statements used by tag.
module procedure_complexity
    use preprocessing, only: options
    use frontend, only: source_file, analysis_request, analyze_file
    use inclusion, only: all_headers, compose_includes, source_locations
    use semantic_views, only: semantic_source
    use syntax, only: statement, classify
    use control_syntax, only: read_control, control_header, read_loop, loop_control, read_goto, goto_spec
    use flint_statements, only: stmt_program, stmt_function, stmt_subroutine, stmt_procedure, stmt_interface, &
        stmt_contains, stmt_empty, stmt_if, stmt_if_stmt, stmt_arithmetic_if, stmt_branch, stmt_guard, stmt_select, &
        stmt_where, stmt_where_stmt, stmt_do, stmt_forall, stmt_forall_stmt, stmt_goto
    implicit none
    private
    public :: measure_complexity, procedure_score

    type procedure_score
        character(:), allocatable :: name,path
        integer :: line=0, cyclomatic=1, nesting=0, statements=0
    end type
contains
    subroutine measure_complexity(path,config,rows,ok)
        character(*), intent(in) :: path
        type(options), intent(in) :: config
        type(procedure_score), allocatable, intent(out) :: rows(:)
        logical, intent(out) :: ok
        type(source_file), target :: source
        type(semantic_source), target :: joined
        type(semantic_source), pointer :: v
        type(source_locations) :: locations
        type(statement), allocatable :: items(:)
        integer, allocatable :: depth(:),selected(:)
        integer :: i,u,n,s,t,p

        call analyze_file(path,config,analysis_request(semantic=.true.,capture_headers=.true.),source,ok)
        if (.not.ok) return
        call compose_includes(path,source,config,all_headers(),joined,ok,locations)
        if (.not.ok) return
        v=>source%index%view
        if (allocated(joined%stmt)) v=>joined
        call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,items)
        allocate(selected(size(v%units)))
        n=0
        do u=1,size(v%units)
            associate(unit=>v%units(u))
                if (unit%closing==0) cycle
                if (.not.any(unit%kind==[stmt_program,stmt_function,stmt_subroutine,stmt_procedure])) cycle
                if (items(items(unit%first)%scope)%kind==stmt_interface) cycle
                n=n+1
                selected(n)=u
            end associate
        end do
        allocate(rows(n))
        allocate(depth(0:ubound(items,1)),source=0)
        do i=1,n
            u=selected(i)
            associate(unit=>v%units(u),row=>rows(i))
                row%name=unit_name(u)
                p=unit%parent
                do while(p>0)
                    row%name=unit_name(p)//'::'//row%name
                    p=v%units(p)%parent
                end do
                t=v%stmt(unit%first)+1
                call locations%locate(v%source_lo(t),row%path,row%line)
                s=unit%first
                if (unit%keyword/=0) s=s+1
                do while(s<unit%closing)
                    if (items(s)%kind==stmt_contains) then
                        if (items(s)%scope==unit%first.or.unit%keyword==0.and.items(s)%scope>=size(v%stmt)) exit
                    end if
                    if (items(s)%kind==stmt_interface) then
                        s=max(s,items(s)%closing)+1
                        cycle
                    end if
                    if (items(s)%kind/=stmt_empty) call score_statement(v,items(s),v%stmt(s+1),depth(s), &
                        depth(items(s)%parent),row)
                    s=s+1
                end do
            end associate
        end do
    contains
        function unit_name(k) result(name)
            integer, intent(in) :: k
            character(:), allocatable :: name
            integer :: a
            a=v%units(k)%name
            name='<main>'
            if (a>0) name=transfer(v%text(v%lo(a)+1:v%hi(a)),repeat(' ',v%hi(a)-v%lo(a)))
        end function
    end subroutine

    subroutine score_statement(v,item,last,depth,parent_depth,row)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: item
        integer, intent(in) :: last,parent_depth
        integer, intent(out) :: depth
        type(procedure_score), intent(inout) :: row
        type(control_header) :: header
        type(loop_control) :: loop
        type(goto_spec) :: jump
        integer :: extra,t

        row%statements=row%statements+1
        depth=parent_depth
        extra=0
        select case(item%kind)
        case(stmt_if,stmt_if_stmt,stmt_where,stmt_where_stmt,stmt_forall,stmt_forall_stmt)
            depth=depth+1
            extra=1
        case(stmt_arithmetic_if)
            depth=depth+1
            extra=2
        case(stmt_do)
            depth=depth+1
            loop=read_loop(v,item%code,last)
            if (loop%variable/=0.or.loop%condition%first/=0.or.loop%concurrent/=0) extra=1
        case(stmt_select)
            depth=depth+1
        case(stmt_branch,stmt_guard)
            ! Plain ELSE, ELSEWHERE and DEFAULT have no test of their own.
            header=read_control(v,item%kind,item%code,last)
            if (header%contents%first/=0) extra=1
        end select
        if (item%kind==stmt_goto.or.item%action_kind==stmt_goto) then
            t=merge(item%code,item%action,item%kind==stmt_goto)
            jump=read_goto(v,t,last)
            if (jump%index%first/=0) then
                ! One branch per listed label plus the fall-through path.
                extra=extra+(jump%labels%last-jump%labels%first)/2+1
            end if
        end if
        row%cyclomatic=row%cyclomatic+extra
        row%nesting=max(row%nesting,depth)
    end subroutine
end module procedure_complexity
