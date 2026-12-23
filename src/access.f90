! Direct syntactic accesses. A role describes a use at this site, not
! a guarantee of execution or an interprocedural effect summary.
module expression_access
    use expressions, only: expression_tree, component_node, reference_node, keyword_node, type_spec_node
    use type_facts, only: reference_binding
    use symbols, only: data_binding, procedure_binding, intrinsic_binding
    implicit none
    private
    public :: classify_access, access_label
    integer, parameter :: read_value=1,write_value=2,base=3,call_site=4,actual=5,uncertain=6, &
                          allocate_object=7,deallocate_object=8,pointer=9,target=10,associate_name=11,type_name=12
    character(12), parameter :: access_label(*)=[character(12)::'read','write','base','call','argument','unknown', &
        'allocate','deallocate','pointer','target','association','type']
contains
    subroutine classify_access(tree,bindings,role,access)
        type(expression_tree), intent(in) :: tree
        type(reference_binding), intent(in) :: bindings(:)
        character(*), intent(in) :: role
        integer, allocatable, intent(inout) :: access(:)
        integer :: i,c,mode
        if (tree%root==0) return
        if (allocated(access)) then
            if (size(access)<tree%count) deallocate(access)
        end if
        if (.not.allocated(access)) allocate(access(2*tree%count))
        select case(role)
        case ('lhs','input','stat','errmsg','iostat','iomsg','size','id','loop_variable')
            mode=write_value
        case ('allocate')
            mode=allocate_object
        case ('deallocate')
            mode=deallocate_object
        case ('pointer')
            mode=pointer
        case ('target')
            mode=target
        case ('association')
            mode=associate_name
        case ('argument')
            mode=actual
        case ('callee')
            mode=call_site
        case ('unit','mold')
            mode=uncertain
        case default
            mode=read_value
        end select
        ! Preorder: pass the enclosing use down the designator only.
        ! A selector inside a written object is still a value expression.
        i=tree%root
        access(i)=mode
        do
            associate(n=>tree%nodes(i))
                c=n%child
                do while(c/=0)
                    mode=read_value
                    select case(n%kind)
                    case (component_node)
                        mode=merge(base,access(i),tree%nodes(c)%next/=0)
                    case (keyword_node)
                        mode=access(i)
                    case (type_spec_node)
                        mode=type_name
                    case (reference_node)
                        if (c==n%child) then
                            mode=access(i)
                            select case(bindings(i)%kind)
                            case (procedure_binding,intrinsic_binding)
                                mode=call_site
                            case (data_binding)
                            case default
                                if (mode==read_value.or.mode==actual) mode=uncertain
                            end select
                        else if (bindings(i)%kind/=data_binding.and.access(i)/=write_value) then
                            mode=actual
                        end if
                    end select
                    access(c)=mode
                    c=tree%nodes(c)%next
                end do
                if (n%child/=0) then
                    i=n%child
                    cycle
                end if
            end associate
            do while(tree%nodes(i)%next==0)
                i=tree%nodes(i)%parent
                if (i==0) return
            end do
            i=tree%nodes(i)%next
        end do
    end subroutine
end module
