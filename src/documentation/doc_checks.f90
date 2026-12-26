module doc_checks
    use documentation, only: document, doc_issue
    use paths, only: exclusions
    implicit none
    private
    public :: check_docs
contains
    subroutine check_docs(doc,path,strict,arguments,total,deferred)
        type(exclusions), intent(in) :: deferred
        type(document), intent(in) :: doc
        character(*), intent(in) :: path
        logical, intent(in) :: strict,arguments
        integer, intent(inout) :: total
        type(doc_issue), allocatable :: issues(:)
        integer :: i,n
        call doc%missing(path,strict,arguments,issues,n)
        do i=1,n
            if (issues(i)%from_header.and..not.strict) then
                if (deferred%matches(issues(i)%source)) cycle
            end if
            print '(a,i0,a)',issues(i)%source//':',issues(i)%line, &
                ': missing-documentation: '//issues(i)%kind//' '//issues(i)%name
            total=total+1
        end do
    end subroutine
end module
