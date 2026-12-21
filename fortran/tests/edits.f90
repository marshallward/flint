! Test physical snapshot edits without linking the formatter or writer.
program test_edits
    use source_edits
    use source_diff, only: write_diff
    implicit none
    character, parameter :: lf=achar(10)
    character(*), parameter :: crlf=achar(13)//lf
    character(*), parameter :: original='! keep'//crlf//'old'//lf//'tail'
    character(*), parameter :: expected='! keep'//crlf//'a'//lf//'b'//lf//'tail!'
    character :: text(len(original)),empty(0)
    character, allocatable :: output(:)
    type(edit) :: batch(4),bad(2)
    integer :: unit
    logical :: ok

    text=transfer(original,text)
    batch(1)=edit(8,8,'a')
    batch(2)=edit(8,8,lf)
    batch(3)=edit(8,11,'b')
    batch(4)=edit(size(text),size(text),'!')
    call apply_edits(text,batch,output,ok)
    if (.not.ok.or.transfer(text,original)/=original) error stop 'Snapshot changed'
    if (size(output)/=len(expected)) error stop 'Wrong edited length'
    if (transfer(output,expected)/=expected) error stop 'Incorrect insertion order'
    if (.not.verify_edits(text,batch,output)) error stop 'Valid edit rejected'
    output(9)='z'
    if (verify_edits(text,batch,output)) error stop 'Wrong replacement accepted'
    output(9)='a'
    output(1)='?'
    if (verify_edits(text,batch,output)) error stop 'Changed prefix accepted'
    open(newunit=unit,status='scratch',form='formatted')
    call write_diff(unit,'test',text,batch,output,ok)
    if (ok) error stop 'Diff accepted a mismatched snapshot'
    call expect_end()

    bad(1)%first=0
    bad(1)%last=1
    call reject(bad(:1))
    bad(1)=edit(3,6,'')
    bad(2)=edit(5,5,'!')
    call reject(bad)
    bad(2)=edit(0,1,'')
    call reject(bad)
    bad(2)=edit(7,6,'')
    call reject(bad)
    bad(2)=edit(7,size(text)+1,'')
    call reject(bad)
    bad(1)=edit(-1,0,'')
    call reject(bad(:1))

    call apply_edits(text,batch(:0),output,ok)
    if (.not.ok) error stop 'Empty batch rejected'
    if (any(text/=output)) error stop 'Empty batch changed bytes'
    call preview(empty,edit(0,0,'new'//lf))
    call expect('@@ -0,0 +1,1 @@')
    call expect('+new')
    call expect_end()
    call preview(['x'],edit(0,1,''))
    call expect('@@ -1,1 +0,0 @@')
    call expect('-x')
    call expect(achar(92)//' No newline at end of file')
    call expect_end()
    call check_hunks()
    call check_builder()
    close(unit)
contains
    subroutine check_builder()
        type(edit_batch) :: list
        integer :: i
        do i=1,100
            call list%append(0,0,repeat('x',i)//lf,i)
        end do
        associate(items=>list%items(:list%count))
            if (any(items%tag/=[(i,i=1,100)])) error stop 'Lost producer tags'
            call apply_edits(empty,items,output,ok)
            if (.not.ok) error stop 'Failed to assemble inserted lines'
            if (size(output)/=5150.or.count(output==lf)/=100) error stop 'Lost inserted bytes'
        end associate
    end subroutine

    subroutine reject(changes)
        type(edit), intent(in) :: changes(:)
        call apply_edits(text,changes,output,ok)
        if (ok.or.allocated(output)) error stop 'Invalid edit produced output'
    end subroutine

    subroutine preview(input,change)
        character, intent(in) :: input(:)
        type(edit), intent(in) :: change
        type(edit) :: one(1)
        one(1)=change
        call apply_edits(input,one,output,ok)
        if (.not.ok) error stop 'Edit failed'
        call write_diff(unit,'test',input,one,output,ok)
        if (.not.ok) error stop 'Diff failed'
        rewind(unit)
        call expect('--- test')
        call expect('+++ test')
    end subroutine

    subroutine check_hunks()
        character(*), parameter :: src=repeat('x'//lf,9)//'end'//lf
        character :: input(len(src))
        integer :: i
        input=transfer(src,input)
        batch(1)=edit(0,2,'a'//lf//'b'//lf)
        batch(2)=edit(18,len(src),'')
        call apply_edits(input,batch(:2),output,ok)
        if (.not.ok) error stop 'Multiline edit failed'
        call write_diff(unit,'test',input,batch(:2),output,ok)
        if (.not.ok) error stop 'Multiline diff failed'
        rewind(unit)
        call expect('--- test')
        call expect('+++ test')
        call expect('@@ -1,4 +1,5 @@')
        call expect('-x')
        call expect('+a')
        call expect('+b')
        do i=1,3
            call expect(' x')
        end do
        call expect('@@ -7,4 +8,3 @@')
        do i=1,3
            call expect(' x')
        end do
        call expect('-end')
        call expect_end()
    end subroutine

    subroutine expect(record)
        character(*), intent(in) :: record
        character(80) :: actual
        read(unit,'(a)') actual
        if (actual/=record) error stop 'Unexpected patch line'
    end subroutine

    subroutine expect_end()
        integer :: status
        read(unit,'()',iostat=status)
        if (.not.is_iostat_end(status)) error stop 'Unexpected patch output'
        rewind(unit)
    end subroutine
end program
