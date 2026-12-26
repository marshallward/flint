! Render identifier matches and outlines from source inquiries.
module source_output
    use flint_source, only: input_file => source_file, name_match, source_outline, outline_entry
    use json_output, only: quoted
    implicit none
    private
    public :: show_match, show_outline
contains
    subroutine show_match(path,input,hit,next_line,shown,modern,json,color,context)
        logical, intent(in) :: modern,json,color
        integer, intent(in) :: context
        character(*), intent(in) :: path
        type(input_file), intent(in) :: input
        type(name_match), intent(in) :: hit
        integer, intent(in) :: next_line
        integer, intent(inout) :: shown
        integer :: line,column,number,last,span(2),right
        character(:), allocatable :: text
        character(*), parameter :: red = achar(27)//'[1;31m', reset = achar(27)//'[0m'

        line=hit%line()
        column=hit%column()
        if (.not.modern) then
            print '(a,i0,a,i0,2a)',path//':',line,':',column,': ',hit%text()
            return
        else if (json) then
            print '(3a,i0,a,i0,3a)', '{"path":',quoted(path),',"line":',line,',"column":',column, &
                ',"name":"',hit%spelling(),'"}'
            return
        end if
        ! Never print the next hit as context. Multiple hits on one
        ! line each retain their own column and highlighted occurrence.
        last=line+min(context,max(0,next_line-line-1))
        do number=min(line,max(line-context,shown+1)),last
            text=input%line_text(number)
            if (number /= line) then
                print '(a,i0,2a)',path//'-',number,'- ',text
            else if (color) then
                span=hit%offsets()
                right=min(len(text),column-1+span(2)-span(1))
                print '(a,i0,a,i0,6a)',path//':',line,':',column,': ', &
                    text(:column-1),red,text(column:right),reset,text(right+1:)
            else
                print '(a,i0,a,i0,2a)',path//':',line,':',column,': ',text
            end if
            shown = number
        end do
    end subroutine

    subroutine show_outline(path,input,flat,ascii,printed_tree)
        logical, intent(in) :: flat,ascii
        logical, intent(inout) :: printed_tree
        character(*), intent(in) :: path
        type(input_file), target, intent(in) :: input
        type(source_outline) :: tree
        type(outline_entry) :: node,ancestor
        integer :: p,width,pos
        character(16) :: number
        character(:), allocatable :: branch, elbow, bar, prefix, label, name

        call input%outline(tree,units_only=flat)
        if (tree%count()==0) return
        if (flat) then
            do pos=1,tree%count()
                node=tree%entry(pos)
                if (node%is_implicit()) then
                    label='program (unnamed)'
                else
                    label=node%text()
                end if
                print '(a,i0,a,i0,2a)',path//':',node%line(),':',node%column(),': ',label
            end do
            return
        end if
        node=tree%entry(tree%count())
        write(number,'(i0)') node%line()
        width = len_trim(number)
        branch = '├── '
        elbow = '└── '
        bar = '│   '
        if (ascii) then
            branch = '|-- '
            elbow = '`-- '
            bar = '|   '
        end if
        if (printed_tree) print '(a)', ''
        print '(a)', path
        printed_tree = .true.
        do pos=1,tree%count()
            node=tree%entry(pos)
            p=node%parent()
            prefix = ''
            if (p > 0) prefix = merge(elbow,branch,node%is_last_child())
            do while (p > 0)
                ancestor=tree%entry(p)
                p=ancestor%parent()
                if (p==0) exit
                if (ancestor%is_last_child()) then
                    prefix = '    '//prefix
                else
                    prefix = bar//prefix
                end if
            end do
            if (node%is_implicit()) then
                label='program (unnamed)'
            else if (node%is_abstract()) then
                label = 'abstract interface'
            else
                label=trim(node%kind())
                name=node%name()
                if (len(name)>0) label=label//' '//name
            end if
            write(number,'(i0)') node%line()
            print '(4a)', adjustr(number(:width)), '  ', prefix, label
        end do
    end subroutine
end module source_output
