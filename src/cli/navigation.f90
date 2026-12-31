module navigation
    use iso_fortran_env, only: error_unit
    use paths, only: selection, exclusions
    use flint_project, only: project_index, project_event_visitor, string, options
    use flint_project, only: event_ambiguous, event_definition, event_label
    use flint_project, only: query_uses, query_calls, query_label, visit_missing, visit_error, visit_ok
    use json_output, only: quoted
    implicit none
    private
    public :: navigate
    type, extends(project_event_visitor) :: renderer
        integer :: command
        logical :: ascii, json, ambiguous = .false., both
        logical, allocatable :: ends(:)
    contains
        procedure :: receive => emit
    end type
contains
    subroutine navigate(paths, config, command, query, depth, ascii, json, status, roots, omit,both)
        type(exclusions), intent(in) :: roots, omit
        type(string), intent(in) :: paths(:)
        type(options), intent(in) :: config
        character(*), intent(in) :: query
        integer, intent(in) :: command, depth
        logical, intent(in) :: ascii, json,both
        integer, intent(out) :: status
        type(project_index), target :: project
        type(selection) :: policy
        logical :: ok
        type(renderer) :: output
        status = visit_error
        policy%roots = roots
        policy%omit = omit
        call project%build(paths, ok, config, policy)
        if (.not. ok) return
        output%command = command
        output%ascii = ascii
        output%json = json
        output%both=both
        allocate(output%ends(16), source=.false.)
        call project%visit(command, query, depth, output, status)
        if (both.and.status==visit_ok) then
            output%command=query_calls
            output%ends=.false.
            call project%visit(query_calls, query, depth, output, status)
        end if
        if (status == visit_missing) write(error_unit,'(a)') &
            'flint '//trim(query_label(command))//': no matching definition: '//query
    end subroutine navigate

    subroutine emit(self, name, role, parent, path, line, level, last)
        class(renderer), intent(inout) :: self
        character(*), intent(in) :: name, parent, path
        integer, intent(in) :: role, line, level
        logical, intent(in) :: last
        character(:), allocatable :: suffix, origin, prefix, bar, arm
        integer :: j
        associate(command => self%command, ambiguous => self%ambiguous, json => self%json, ascii => self%ascii)
            if (role == event_ambiguous) then
                if (.not. ambiguous) write(error_unit,'(a)') &
                    'flint '//trim(query_label(command))//': ambiguous name; qualify the definition:'
                ambiguous = .true.
                write(error_unit,'(a)') '  '//name//'  '//path
            else if (json) then
                origin = 'null'
                if (len(parent) > 0) origin = quoted(parent)
                suffix=''
                if (self%both) suffix=',"direction":'//quoted(trim(query_label(command)))
                print '(a,i0,a,i0,a)', '{"name":'//quoted(name)//',"kind":'//quoted(trim(event_label(role)))// &
                    ',"parent":'//origin//suffix// &
                    ',"path":'//quoted(path)//',"line":',line,',"depth":',level,'}'
            else
                if (self%both.and.level==0) print '(a)',trim(query_label(command))//':'
                prefix = ''
                if (level > 0 .and. command /= query_uses) then
                    if (level > size(self%ends)) self%ends = [self%ends,self%ends]
                    self%ends(level) = last
                    bar = '│   '
                    arm = merge('└── ', '├── ', last)
                    if (ascii) then
                        bar = '|   '
                        arm = merge('`-- ', '|-- ', last)
                    end if
                    do j = 1, level-1
                        if (self%ends(j)) then
                            prefix = prefix//'    '
                        else
                            prefix = prefix//bar
                        end if
                    end do
                    prefix = prefix//arm
                end if
                suffix = ''
                if (role /= event_definition) suffix = ' ['//trim(event_label(role))//']'
                print '(a,i0)', prefix//name//suffix//'  '//path//':',line
            end if
        end associate
    end subroutine emit
end module
