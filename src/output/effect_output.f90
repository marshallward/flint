! Render the statement inquiry without inferring reachability or evaluation order.
module effect_output
    use flint_semantics, only: semantic_index, statement_effects
    use flint_effects, only: effect_transfer, phase_initial, evidence_implicit, gap_environment
    use json_output, only: json_buffer
    implicit none
    private
    public :: write_effects
    character(16), parameter :: operation(effect_transfer)=[character(16) :: &
        'read','define','undefine','allocate','deallocate','associate','disassociate','invalidate','invoke', &
        'target','shape','presence','allocation','association','io','sync','finalize','ieee','type','length', &
        'pending','wait','random','clock','environment','command','transfer']
    character(16), parameter :: phase(phase_initial)=[character(16) :: &
        'evaluate','entry','body','success','error','iteration','completion','eof','eor', &
        'iteration_end','termination','initial']
    character(10), parameter :: evidence(evidence_implicit)=[character(10) :: 'direct','interface','intrinsic','implicit']
    character(12), parameter :: gap(0:trailz(gap_environment))=[character(12) :: &
        'syntax','identity','interface','body','implicit','control','io','intrinsic','statement','alias','environment']
contains
    subroutine write_effects(out,json,idx,r)
        type(json_buffer), intent(inout) :: out
        logical, intent(in) :: json
        type(semantic_index), intent(in) :: idx
        type(statement_effects), intent(in) :: r
        character(:), allocatable :: name
        integer :: i,t
        logical :: first

        if (json) call out%put(',"events":[')
        do i=1,r%count
            associate(e=>r%events(i))
                t=0
                if (e%subject>0) t=r%subjects(e%subject)%token
                name=''
                if (t>0) name=idx%spelling(t)
                if (json) then
                    if (i>1) call out%put(',')
                    call out%string('{"operation":',trim(operation(e%operation)))
                    if (t>0) then
                        call out%string(',"name":',name)
                        call out%put(',"token":',t)
                    end if
                    if (e%subject>0) then
                        associate(obj=>r%subjects(e%subject))
                            if (obj%selected) call out%put(',"selected":true')
                            if (obj%indirect) call out%put(',"indirect":true')
                            if (obj%image/=0) call out%put(',"image_token":',obj%image)
                        end associate
                    end if
                    call out%string(',"phase":',trim(phase(e%phase)))
                    call out%string(',"evidence":',trim(evidence(e%evidence)))
                    if (e%possible) call out%put(',"possible":true')
                    if (e%masked) call out%put(',"masked":true')
                    if (e%guard>0) call out%put(',"guard":',e%guard)
                    call out%put('}')
                else
                    if (i>1) call out%put(',')
                    call out%put(' '//trim(operation(e%operation)))
                    if (e%possible) call out%put('?')
                    if (t>0) call out%put(' '//name)
                    if (e%phase/=1) call out%put(' ['//trim(phase(e%phase))//']')
                    if (e%masked.or.e%guard/=0) call out%put(' [guarded]')
                end if
            end associate
        end do
        if (json) then
            call out%put('],"gaps":[')
        else if (r%gaps/=0) then
            call out%put('  gaps: ')
        end if
        first=.true.
        do i=0,ubound(gap,1)
            if (.not.btest(r%gaps,i)) cycle
            if (.not.first) call out%put(',')
            if (json) then
                call out%string('',trim(gap(i)))
            else
                call out%put(trim(gap(i)))
            end if
            first=.false.
        end do
        if (json) call out%put(']')
    end subroutine
end module effect_output
