! Grammar requirements at an expression site. A category/shape conflict
! is useful evidence; agreement does not establish constant expression
! status, definability, pointer association or generic resolution.
module expression_requirements
    use type_facts, only: type_fact
    use symbols, only: unknown,whole,boolean,string_type,floating,cmplx_type
    use syntax, only: statement
    use declarations, only: spelling
    use expansion, only: semantic_source
    use expression_regions, only: expression_region
    implicit none
    private
    public :: expression_requirement, read_requirement
    type expression_requirement
        integer :: rule=0
        character(12) :: category='',rank=''
        logical :: variable=.false.,constant=.false.,default_kind=.false.
    contains
        procedure :: compare
    end type
contains
    function compare(self,fact) result(verdict)
        class(expression_requirement), intent(in) :: self
        type(type_fact), intent(in) :: fact
        character(8) :: verdict
        logical :: known
        verdict='conflict'
        known=fact%category/=unknown
        if (known) then
            select case(self%category)
            case ('integer')
                if (fact%category/=whole) return
            case ('logical')
                if (fact%category/=boolean) return
            case ('character')
                if (fact%category/=string_type) return
            case ('numeric')
                if (.not.any(fact%category==[whole,floating,cmplx_type])) return
            end select
        end if
        select case(self%rank)
        case ('scalar')
            if (fact%rank>0) return
        case ('array')
            if (fact%rank==0) return
        case ('scalar_or_1')
            if (fact%rank>1) return
        end select
        verdict='unknown'
        if (self%rank/=''.and.fact%rank<0) return
        if (self%category/=''.and..not.known) return
        if (self%default_kind.and.fact%kind/='default') return
        if (self%category/=''.or.self%rank/='') verdict='agrees'
    end function

    subroutine read_requirement(v,item,r,e)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: item
        type(expression_region), intent(in) :: r
        type(expression_requirement), intent(out) :: e
        character(16) :: kind
        kind=item%kind
        if (item%action/=0.and.r%role/='condition') kind=spelling(v%text,v%lo,v%hi,item%action)
        select case(r%role)
        case ('condition','mask','quiet')
            e=expression_requirement(1025,'logical','scalar')
            if (kind=='arithmetic-if') e=expression_requirement(1028,'numeric','scalar')
            if (kind=='where'.or.kind=='where-stmt') e%rank='array'
            if (kind=='branch') e%rank=''
        case ('lhs','input')
            e=expression_requirement(902,variable=.true.)
        case ('nullify')
            e=expression_requirement(943,variable=.true.)
        case ('allocate','deallocate')
            e=expression_requirement(934,variable=.true.)
        case ('pointer','target')
            e%rule=1034
            e%variable=r%role=='pointer'
        case ('stat')
            e=expression_requirement(946,'integer','scalar',variable=.true.)
        case ('errmsg')
            e=expression_requirement(931,'character','scalar',variable=.true.,default_kind=.true.)
        case ('iomsg')
            e=expression_requirement(1207,'character','scalar',variable=.true.,default_kind=.true.)
        case ('newunit','iolength','iostat','size','id','label_variable')
            e=expression_requirement(907,'integer','scalar',variable=.true.)
            if (r%role=='id') e%rule=1214
        case ('acquired_lock')
            e=expression_requirement(904,'logical','scalar',variable=.true.)
        case ('source','mold')
            e%rule=932
        case ('unit')
            e%rule=1201
            if (kind/='read'.and.kind/='write') e=expression_requirement(1202,'integer','scalar')
        case ('file')
            e=expression_requirement(1206,'character','scalar',default_kind=.true.)
        case ('advance','asynchronous','blank','decimal','delim','pad','round','sign','access','action', &
              'encoding','form','position','status','leading_zero')
            e=expression_requirement(1026,'character','scalar',default_kind=.true.)
        case ('bind_name')
            e=expression_requirement(1031,'character','scalar',constant=.true.,default_kind=.true.)
        case ('kind','rank','data_repeat')
            e=expression_requirement(1032,'integer','scalar',constant=.true.)
            if (r%role=='data_repeat') e%rule=847
        case ('parameter','data_value')
            e=expression_requirement(1030,constant=.true.)
            if (r%role=='data_value') e%rule=848
        case ('data_object')
            e=expression_requirement(842,variable=.true.)
            if (r%implied_index/=0) e%rule=844
        case ('initializer')
            if (allocated(item%decl)) then
                if (spelling(v%text,v%lo,v%hi,r%tokens%first-1)=='=') e=expression_requirement(1030,constant=.true.)
            else if (kind=='enumerator'.or.kind=='type-parameter') then
                e=expression_requirement(1032,'integer','scalar',constant=.true.)
            end if
        case ('length','lower_bound','upper_bound','lower_cobound','upper_cobound')
            e=expression_requirement(1029,'integer','scalar')
            if (kind=='allocate'.or.kind=='change') e%rule=1027
            if (r%role=='lower_bound'.or.r%role=='upper_bound') then
                e%rank='scalar_or_1'
                e%rule=1027
            end if
        case ('loop_variable')
            e=expression_requirement(1124,'integer','scalar',variable=.true.)
            if (r%data_set/=0) e=expression_requirement(845,'integer','scalar',variable=.true.)
        case ('loop_start','loop_end','loop_step')
            e=expression_requirement(1027,'integer','scalar')
            if (r%data_set/=0) e%constant=.true.
        case ('image_set')
            e=expression_requirement(1171,'integer','scalar_or_1')
        case ('cosubscript','team_number','new_index','until_count','rec','pos','recl','goto_index','return_code','wait_id')
            e=expression_requirement(1027,'integer','scalar')
        case ('case_lower','case_upper','case_value')
            e=expression_requirement(1149,rank='scalar',constant=.true.)
        end select
    end subroutine
end module
