! Inventory physical CPP directives, including branches a single build skips.
module macro_inventory
    use flint_macros, only: macro_index, macro_visitor, string
    use json_output, only: quoted
    implicit none
    private
    public :: report_macros
    type, extends(macro_visitor) :: renderer
        character(:), allocatable :: query
        logical :: json
    contains
        procedure :: accept => emit
    end type
contains
    subroutine report_macros(paths,query,json,status)
        type(string), intent(in) :: paths(:)
        character(*), intent(in) :: query
        logical, intent(in) :: json
        integer, intent(out) :: status
        type(macro_index) :: index
        type(renderer) :: output
        integer :: i
        logical :: ok
        status=2
        if (len(query)>0) then
            output%query=query
            output%json=json
            call index%build(paths,ok,output)
        else
            call index%build(paths,ok)
        end if
        if (.not.ok) return
        associate(keys=>index%keys,totals=>index%totals,includes=>index%includes)
            status=0
            if (len(query)>0) then
                if (.not.keys%has(query)) status=1
                return
            end if
            if (.not.json) then
                print '(i0,a,i0,a,i0,a)',count(totals%tests>0),' names tested; ',keys%n,' names total; ',includes,' includes'
                print '(i0,a)',count(totals%before_set>0),' names tested before an unconditional local #define or #undef'
                print '(a)','   Tests  Before set  Defines   Undefs  Name'
            end if
            do i=1,keys%n
                associate(c=>totals(i),name=>keys%list(i)%value)
                    if (json) then
                        print '(a,i0,a,i0,a,i0,a,i0,a)', '{"name":'//quoted(name)//',"tests":',c%tests, &
                            ',"before_set":',c%before_set,',"defines":',c%definitions,',"undefs":',c%undefinitions,'}'
                    else
                        print '(i8,i12,2i9,2x,a)', c%tests,c%before_set,c%definitions,c%undefinitions,name
                    end if
                end associate
            end do
        end associate
    end subroutine

    subroutine emit(self,name,path,line,op,body)
        class(renderer), intent(inout) :: self
        character(*), intent(in) :: name,path,op,body
        integer, intent(in) :: line
        if (self%query/=name) return
        if (self%json) then
            print '(a,i0,a)', '{"name":'//quoted(name)//',"path":'//quoted(path)// &
                ',"line":',line,',"directive":'//quoted(op)//'}'
        else
            print '(a,i0,a)', path//':',line,': #'//trim(body)
        end if
    end subroutine
end module
