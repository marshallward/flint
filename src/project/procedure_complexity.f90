! Syntactic decision counts over the same expanded statements used by tag.
module procedure_complexity
    use preprocessing, only: options
    use procedure_sources, only: procedure_file
    use semantic_views, only: semantic_source
    use syntax, only: statement
    use control_syntax, only: read_control, control_header, read_loop, loop_control, read_goto, goto_spec
    use flint_statements, only: stmt_interface, stmt_empty, stmt_if, stmt_if_stmt, stmt_arithmetic_if, &
        stmt_branch, stmt_guard, stmt_select, &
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
        type(procedure_file), target :: file
        type(semantic_source), pointer :: v
        integer, allocatable :: depth(:)
        integer :: i,s

        call file%load(path,config,ok)
        if (.not.ok) return
        v=>file%view()
        allocate(rows(size(file%bodies)))
        allocate(depth(0:ubound(file%items,1)),source=0)
        do i=1,size(rows)
            associate(body=>file%bodies(i),row=>rows(i),items=>file%items)
                row%name=body%name
                row%path=body%path
                row%line=body%line
                s=body%first
                do while(s<=body%last)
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
