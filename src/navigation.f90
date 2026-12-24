module navigation
    use iso_fortran_env, only: error_unit
    use paths, only: selection, exclusions
    use flint_project, only: project_index, project_visitor, string, options
    use json_output, only: quoted
    implicit none
    private
    public :: navigate
    type, extends(project_visitor) :: renderer
        character(:), allocatable :: command
        logical :: ascii,json,ambiguous=.false.
        logical, allocatable :: ends(:)
    contains
        procedure :: accept => emit
    end type
contains
    subroutine navigate(paths,config,command,query,depth,ascii,json,status,roots,omit)
        type(exclusions), intent(in) :: roots,omit
        type(string), intent(in) :: paths(:)
        type(options), intent(in) :: config
        character(*), intent(in) :: command,query
        integer, intent(in) :: depth
        logical, intent(in) :: ascii,json
        integer, intent(out) :: status
        type(project_index), target :: project
        type(selection) :: policy
        logical :: ok
        type(renderer) :: output
        status=2
        policy%roots=roots
        policy%omit=omit
        call project%build(paths,config,ok,policy)
        if (.not.ok) return
        output%command=command
        output%ascii=ascii
        output%json=json
        allocate(output%ends(16),source=.false.)
        call project%visit(command,query,depth,output,status)
        if (status==1) write(error_unit,'(a)') 'flint '//command//': no matching definition: '//query
    end subroutine

    subroutine emit(self,name,role,parent,path,line,level,last)
        class(renderer), intent(inout) :: self
        character(*), intent(in) :: name,role,parent,path
        integer, intent(in) :: line,level
        logical, intent(in) :: last
        character(:), allocatable :: suffix,origin,prefix,bar,arm
        integer :: j
        associate(command=>self%command,ambiguous=>self%ambiguous,json=>self%json,ascii=>self%ascii)
            if (role=='ambiguous') then
                if (.not.ambiguous) write(error_unit,'(a)') 'flint '//command//': ambiguous name; qualify the definition:'
                ambiguous=.true.
                write(error_unit,'(a)') '  '//name//'  '//path
            else if (json) then
                origin='null'
                if (len(parent)>0) origin=quoted(parent)
                print '(a,i0,a,i0,a)', '{"name":'//quoted(name)//',"kind":'//quoted(role)//',"parent":'//origin// &
                    ',"path":'//quoted(path)//',"line":',line,',"depth":',level,'}'
            else
                prefix=''
                if (level>0.and.command/='uses') then
                    if (level>size(self%ends)) self%ends=[self%ends,self%ends]
                    self%ends(level)=last
                    bar='│   '
                    arm=merge('└── ','├── ',last)
                    if (ascii) then
                        bar='|   '
                        arm=merge('`-- ','|-- ',last)
                    end if
                    do j=1,level-1
                        if (self%ends(j)) then
                            prefix=prefix//'    '
                        else
                            prefix=prefix//bar
                        end if
                    end do
                    prefix=prefix//arm
                end if
                suffix=''
                if (role/='definition') suffix=' ['//role//']'
                print '(a,i0)', prefix//name//suffix//'  '//path//':',line
            end if
        end associate
    end subroutine
end module
