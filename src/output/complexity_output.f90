module complexity_output
    use preprocessing, only: options, string
    use procedure_complexity, only: measure_complexity, procedure_score
    use json_output, only: quoted
    implicit none
    private
    public :: report_complexity
    type file_scores
        type(procedure_score), allocatable :: rows(:)
    end type
    type position
        integer :: file,row
    end type
contains
    subroutine report_complexity(files,config,json,ok)
        type(string), intent(in) :: files(:)
        type(options), intent(in) :: config
        logical, intent(in) :: json
        logical, intent(out) :: ok
        type(file_scores), allocatable :: scores(:)
        type(position), allocatable :: order(:)
        integer, allocatable :: offset(:)
        integer :: i,j,k,n,highest

        allocate(scores(size(files)))
        highest=0
        n=0
        ok=.true.
        do i=1,size(files)
            call measure_complexity(files(i)%value,config,scores(i)%rows,ok)
            if (.not.ok) return
            highest=max(highest,maxval(scores(i)%rows%cyclomatic))
            n=n+size(scores(i)%rows)
        end do
        ! Stable counting sort: ties retain file and source order.
        allocate(order(n))
        allocate(offset(highest+1),source=0)
        do i=1,size(files)
            do j=1,size(scores(i)%rows)
                k=scores(i)%rows(j)%cyclomatic
                offset(k)=offset(k)+1
            end do
        end do
        do k=highest,1,-1
            offset(k)=offset(k)+offset(k+1)
        end do
        do i=1,size(files)
            do j=1,size(scores(i)%rows)
                k=scores(i)%rows(j)%cyclomatic+1
                offset(k)=offset(k)+1
                order(offset(k))=position(i,j)
            end do
        end do
        if (json) then
            print '(a)', '['
        else
            print '(a)', 'Cyclomatic  Nesting  Statements  Procedure  Location'
        end if
        do k=1,n
            associate(r=>scores(order(k)%file)%rows(order(k)%row))
                if (json) then
                    print '(a,4(a,i0),a)', '  {"name":'//quoted(r%name)//',"path":'//quoted(r%path), &
                        ',"line":',r%line,',"cyclomatic":',r%cyclomatic,',"nesting":',r%nesting, &
                        ',"statements":',r%statements,trim(merge('},','} ',k<n))
                else
                    print '(i10,i9,i12,2(2x,a),a,i0)', r%cyclomatic,r%nesting,r%statements,r%name,r%path,':',r%line
                end if
            end associate
        end do
        if (json) print '(a)', ']'
    end subroutine
end module complexity_output
