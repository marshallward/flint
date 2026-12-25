! Effects of standard generic subroutines (16.9). The caller must first
! establish intrinsic visibility. Match the complete argument list before
! publishing any positions, using the same association rules as functions.
module intrinsic_actions
    use intrinsic_catalog, only: procedures, generic_subroutine, argument_form, max_dummies
    use argument_association, only: associate_actuals, matched
    use flint_effects, only: effect_clock, effect_random, effect_command, effect_environment, effect_sync, effect_transfer
    use expressions, only: expression_tree, read_expression, reference_node
    use semantic_views, only: semantic_source
    use declarations, only: span
    implicit none
    private
    public :: action_contract, intrinsic_contract, map_action
    integer, parameter, public :: input=1, output=2, update_value=3, message=4, status=5, move_from=6, move_to=7, &
        callback=8, partial_update=9
    type action_contract
        type(argument_form) :: form
        integer :: mode(max_dummies)=0
        integer :: state=0
        logical :: known=.false.
    end type
contains
    function intrinsic_contract(id) result(c)
        integer, intent(in) :: id
        type(action_contract) :: c
        if (id<=0.or.id>size(procedures)) return
        if (procedures(id)%family/=generic_subroutine) return
        select case(procedures(id)%name)
        case('cpu_time')
            call set(effect_clock,1,[character(16)::'time'],[output])
        case('date_and_time')
            call set(effect_clock,0,[character(16)::'date','time','zone','values'],[output,output,output,output])
        case('system_clock')
            call set(effect_clock,0,[character(16)::'count','count_rate','count_max'],[output,output,output])
        case('random_init')
            call set(effect_random,2,[character(16)::'repeatable','image_distinct'],[input,input])
        case('random_number')
            call set(effect_random,1,[character(16)::'harvest'],[output])
        case('random_seed')
            call set(effect_random,0,[character(16)::'size','put','get'],[output,input,output])
        case('get_command')
            call set(effect_environment,0,[character(16)::'command','length','status','errmsg'],[output,output,status,message])
        case('get_command_argument')
            call set(effect_environment,1,[character(16)::'number','value','length','status','errmsg'], &
                     [input,output,output,status,message])
        case('get_environment_variable')
            call set(effect_environment,1,[character(16)::'name','value','length','status','trim_name','errmsg'], &
                     [input,output,output,status,input,message])
        case('execute_command_line')
            call set(effect_command,1,[character(16)::'command','wait','exitstat','cmdstat','cmdmsg'], &
                     [input,input,output,status,message])
        case('move_alloc')
            call set(effect_transfer,2,[character(16)::'from','to','stat','errmsg'],[move_from,move_to,status,message])
        case('mvbits')
            call set(0,5,[character(16)::'from','frompos','len','to','topos'],[input,input,input,partial_update,input])
        case('event_query')
            call set(effect_sync,2,[character(16)::'event','count','stat'],[input,output,status])
        case('atomic_ref')
            call set(effect_sync,2,[character(16)::'value','atom','stat'],[output,input,status])
        case('atomic_define')
            call set(effect_sync,2,[character(16)::'atom','value','stat'],[output,input,status])
        case('atomic_cas')
            call set(effect_sync,4,[character(16)::'atom','old','compare','new','stat'],[update_value,output,input,input,status])
        case('atomic_add','atomic_and','atomic_or','atomic_xor')
            call set(effect_sync,2,[character(16)::'atom','value','stat'],[update_value,input,status])
        case('atomic_fetch_add','atomic_fetch_and','atomic_fetch_or','atomic_fetch_xor')
            call set(effect_sync,3,[character(16)::'atom','value','old','stat'],[update_value,input,output,status])
        case('co_broadcast')
            call set(effect_sync,2,[character(16)::'a','source_image','stat','errmsg'],[update_value,input,status,message])
        case('co_max','co_min','co_sum')
            call set(effect_sync,1,[character(16)::'a','result_image','stat','errmsg'],[update_value,input,status,message])
        case('co_reduce')
            call set(effect_sync,2,[character(16)::'a','operation','result_image','stat','errmsg'], &
                     [update_value,callback,input,status,message])
        end select
    contains
        subroutine set(state,required,names,modes)
            integer, intent(in) :: state,required,modes(:)
            character(16), intent(in) :: names(:)
            c%state=state
            c%form%required=required
            c%form%dummy(:size(names))=names
            c%mode(:size(modes))=modes
            c%known=.true.
        end subroutine
    end function

    subroutine map_action(c,v,first,last,slots)
        type(action_contract), intent(in) :: c
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: first,last
        integer, allocatable, intent(out) :: slots(:)
        type(expression_tree) :: tree
        integer :: base,values(max_dummies),check,n
        if (.not.c%known) return
        call read_expression(v,span(first,last),tree)
        base=tree%root
        if (base==0) return
        if (tree%nodes(base)%kind==reference_node) base=tree%nodes(base)%child
        n=count(c%mode/=0)
        call associate_actuals(v,tree,base,c%form%dummy(:n),values(:n),check,source_slots=slots)
        if (check/=matched.or.any(values(:c%form%required)==0)) then
            if (allocated(slots)) deallocate(slots)
        end if
    end subroutine
end module
