! Query linked summaries without building documentation or retaining token views.
module navigation
    use iso_fortran_env, only: error_unit
    use omp_lib, only: omp_get_max_threads, omp_get_num_procs
    use bulk_scanner, only: lower, inactive_bit, newline
    use preprocessing, only: string, options
    use frontend, only: source_file, analysis_request, analyze_file
    use project, only: project_file, project_unit, unit_model, summarize, collect_project, names
    use symbols, only: procedure_binding, type_binding, ambiguous_binding, indirect_binding
    use graphs, only: graph_node, connect
    use tagging, only: quoted
    implicit none
    private
    public :: navigate
    type, extends(project_file) :: summary
        integer, allocatable :: ends(:)
    end type
contains
    subroutine scan(path,config,file)
        character(*), intent(in) :: path
        type(options), intent(in) :: config
        type(summary), intent(out) :: file
        type(source_file) :: source
        logical :: ok
        integer :: n
        call analyze_file(path,config,analysis_request(semantic=.true.,capture_headers=.true.),source,ok)
        if (.not.ok) return
        call summarize(source%index%view,file,ok,history=source%history,navigation=.true.)
        if (.not.ok) then
            write(error_unit,'(a)') 'Cannot summarize '//path
            return
        end if
        n=source%index%lexemes
        file%ends=pack(abs(source%index%ends(:n)),iand(int(source%index%kinds(:n)),inactive_bit-1)==newline)
    end subroutine

    integer function line_at(file,offset) result(line)
        type(summary), intent(in) :: file
        integer, intent(in) :: offset
        integer :: last,mid
        line=1
        last=size(file%ends)+1
        do while(line<last)
            mid=(line+last)/2
            if (file%ends(mid)<=offset) then
                line=mid+1
            else
                last=mid
            end if
        end do
    end function

    subroutine navigate(paths,config,command,query,depth,ascii,json,status)
        type(string), intent(in) :: paths(:)
        type(options), intent(in) :: config
        character(*), intent(in) :: command,query
        integer, intent(in) :: depth
        logical, intent(in) :: ascii,json
        integer, intent(out) :: status
        type(summary), allocatable, target :: files(:)
        type(unit_model), target :: external
        type(project_unit), allocatable :: units(:)
        type(graph_node), allocatable :: nodes(:)
        integer, allocatable :: visited(:)
        integer :: i,j,k,parent,workers,root,hits
        logical :: ok
        character(:), allocatable :: label,kind

        status=2
        workers=max(1,min(size(paths),omp_get_max_threads(),omp_get_num_procs(),6))
        allocate(files(size(paths)))
        !$omp parallel do schedule(dynamic) num_threads(workers)
        do i=1,size(paths)
            call scan(paths(i)%value,config,files(i))
        end do
        !$omp end parallel do
        if (any(.not.files%complete)) return
        call collect_project(files,external,units,ok)
        if (.not.ok) return
        allocate(nodes(size(units)))
        hits=0
        do i=2,size(units)
            associate(u=>units(i))
                label=u%unit%name
                if (u%unit%kind=='block') label='(block)'
                parent=u%parent
                if (parent>1.and.u%root/=i) label=nodes(parent)%label//'::'//label
                nodes(i)%label=label
                nodes(i)%key=lower(label)
                if (u%root==0.or.u%unit%body) cycle
                if (query/=u%key.and.query/=nodes(i)%key) cycle
                select case(u%unit%kind)
                case ('type')
                    if (command/='extends'.and.command/='uses') cycle
                case ('function','subroutine','procedure','interface','program')
                    if (command=='extends') cycle
                case default
                    cycle
                end select
                hits=hits+1
                nodes(i)%root=.true.
                root=i
            end associate
        end do
        if (hits==0) then
            write(error_unit,'(a)') 'flint '//command//': no matching definition: '//query
            status=1
            return
        else if (hits>1) then
            write(error_unit,'(a)') 'flint '//command//': ambiguous name; qualify the definition:'
            do i=2,size(units)
                if (nodes(i)%root) write(error_unit,'(a)') '  '//nodes(i)%label//'  '//paths(units(i)%file)%value
            end do
            return
        end if
        status=0
        do i=2,size(units)
            associate(u=>units(i))
                if (command=='calls'.or.command=='callers') then
                    do j=1,size(u%calls)
                        k=u%calls(j)%target
                        if (k>1) call connect(nodes,i,k)
                    end do
                    cycle
                end if
                if (.not.allocated(u%bindings)) cycle
                do j=1,size(u%bindings)
                    associate(site=>u%unit%sites(j),answer=>u%bindings(j))
                        if (answer%kind/=procedure_binding.and.answer%kind/=type_binding) cycle
                        if (answer%owner<=1) cycle
                        if (command=='extends') then
                            if (site%form=='E'.and.answer%kind==type_binding) call connect(nodes,answer%owner,i)
                            cycle
                        end if
                        if (answer%owner/=root) cycle
                        select case(site%form)
                        case ('I')
                            kind='import'
                        case ('E')
                            kind='extends'
                        case ('T')
                            kind='declaration'
                        case default
                            kind='call'
                            if (answer%kind==type_binding) kind='constructor'
                        end select
                        call emit(i,site%offset,nodes(i)%label,kind,1,root,'')
                    end associate
                end do
            end associate
        end do
        if (command=='uses') return
        allocate(visited(size(units)),source=huge(1))
        call walk(root,0,0,'','')
    contains
        recursive subroutine walk(id,level,from,prefix,branch)
            integer, intent(in) :: id,level,from
            character(*), intent(in) :: prefix,branch
            integer :: h,total,child
            integer, allocatable :: children(:)
            character(:), allocatable :: stem,arm,name
            type(names) :: missing
            integer, allocatable :: offsets(:)
            if (visited(id)<=level) then
                call emit(id,units(id)%unit%offset,nodes(id)%label,'seen',level,from,prefix//branch)
                return
            end if
            visited(id)=level
            call emit(id,units(id)%unit%offset,nodes(id)%label,'definition',level,from,prefix//branch)
            if (level>=depth) return
            if (command=='callers') then
                if (allocated(nodes(id)%callers)) children=nodes(id)%callers
            else
                if (allocated(nodes(id)%calls)) children=nodes(id)%calls
            end if
            if (.not.allocated(children)) allocate(children(0))
            ! A component call cannot safely be attributed to a procedure
            ! just because the binding name matches its spelling.
            if (command=='calls'.and.allocated(units(id)%bindings)) then
                associate(u=>units(id))
                    allocate(offsets(size(u%bindings)))
                    do h=1,size(u%bindings)
                        associate(s=>u%unit%sites(h),b=>u%bindings(h))
                            if (s%form/='C'.and.s%form/='D') cycle
                            if (b%kind==procedure_binding.and.b%owner>1) cycle
                            name=u%unit%spellings(s%first:s%last)
                            if (s%form=='D') name='%'//name
                            if (b%kind==ambiguous_binding) name=name//' (ambiguous)'
                            if (b%kind==indirect_binding) name=name//' (indirect)'
                            if (missing%has(name)) cycle
                            call missing%add(name)
                            offsets(missing%n)=s%offset
                        end associate
                    end do
                end associate
            end if
            stem=prefix
            if (level>0) then
                if (branch=='├── '.or.branch=='|-- ') then
                    stem=prefix//'│   '
                    if (ascii) stem=prefix//'|   '
                else
                    stem=stem//'    '
                end if
            end if
            total=size(children)+missing%n
            do h=1,total
                arm=merge('├── ','└── ',h<total)
                if (ascii) arm=merge('|-- ','`-- ',h<total)
                if (h<=size(children)) then
                    child=children(h)
                    call walk(child,level+1,id,stem,arm)
                else
                    child=h-size(children)
                    call emit(id,offsets(child),missing%list(child)%value,'unresolved',level+1,id,stem//arm)
                end if
            end do
        end subroutine

        subroutine emit(id,offset,name,role,level,from,prefix)
            integer, intent(in) :: id,offset,level,from
            character(*), intent(in) :: name,role,prefix
            integer :: f,line
            character(:), allocatable :: suffix,origin
            f=units(id)%file
            line=line_at(files(f),offset)
            if (json) then
                origin='null'
                if (from>0) origin=quoted(nodes(from)%label)
                print '(a,i0,a,i0,a)', '{"name":'//quoted(name)//',"kind":'//quoted(role)//',"parent":'//origin// &
                    ',"path":'//quoted(paths(f)%value)//',"line":',line,',"depth":',level,'}'
            else
                suffix=''
                if (role/='definition') suffix=' ['//role//']'
                print '(a,i0)', prefix//name//suffix//'  '//paths(f)%value//':',line
            end if
        end subroutine
    end subroutine
end module
