! Procedure boundaries and names shared by syntax-only procedure reports.
module procedure_sources
    use preprocessing, only: options
    use frontend, only: source_file, analysis_request, analyze_file
    use inclusion, only: all_headers, compose_includes, source_locations, primary_map
    use semantic_views, only: semantic_source
    use syntax, only: statement, classify
    use flint_statements, only: stmt_program, stmt_function, stmt_subroutine, stmt_procedure, stmt_interface, stmt_contains
    implicit none
    private
    public :: procedure_file, procedure_body

    type procedure_body
        character(:), allocatable :: name,path
        integer :: line,first,last,closing
    end type
    type procedure_file
        type(source_file) :: source
        type(semantic_source) :: joined
        type(source_locations) :: locations
        type(primary_map) :: mapping
        type(statement), allocatable :: items(:)
        type(procedure_body), allocatable :: bodies(:)
    contains
        procedure :: load
        procedure :: view
    end type
contains
    function view(self) result(v)
        class(procedure_file), target, intent(in) :: self
        type(semantic_source), pointer :: v
        v=>self%source%index%view
        if (allocated(self%joined%stmt)) v=>self%joined
    end function

    subroutine load(self,path,config,ok)
        class(procedure_file), target, intent(out) :: self
        character(*), intent(in) :: path
        type(options), intent(in) :: config
        logical, intent(out) :: ok
        type(semantic_source), pointer :: v
        integer, allocatable :: selected(:)
        integer :: i,u,n,s,t,p
        call analyze_file(path,config,analysis_request(semantic=.true.,capture_headers=.true.),self%source,ok)
        if (.not.ok) return
        call compose_includes(path,self%source,config,all_headers(),self%joined,ok,self%locations,self%mapping)
        if (.not.ok) return
        v=>self%view()
        call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,self%items)
        allocate(selected(size(v%units)))
        n=0
        do u=1,size(v%units)
            associate(unit=>v%units(u))
                if (unit%closing==0) cycle
                if (.not.any(unit%kind==[stmt_program,stmt_function,stmt_subroutine,stmt_procedure])) cycle
                if (self%items(self%items(unit%first)%scope)%kind==stmt_interface) cycle
                n=n+1
                selected(n)=u
            end associate
        end do
        allocate(self%bodies(n))
        do i=1,n
            u=selected(i)
            associate(unit=>v%units(u),body=>self%bodies(i))
                body%name=unit_name(u)
                p=unit%parent
                do while(p>0)
                    body%name=unit_name(p)//'::'//body%name
                    p=v%units(p)%parent
                end do
                t=v%stmt(unit%first)+1
                call self%locations%locate(v%source_lo(t),body%path,body%line)
                body%first=unit%first+merge(1,0,unit%keyword/=0)
                body%closing=unit%closing
                body%last=unit%closing-1
                do s=body%first,body%last
                    if (self%items(s)%kind/=stmt_contains) cycle
                    p=self%items(s)%scope
                    if (p==unit%first.or.(unit%keyword==0.and.p>=size(v%stmt))) then
                        body%last=s-1
                        exit
                    end if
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
end module procedure_sources
