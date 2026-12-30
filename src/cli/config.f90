! Parse TOML directly into the formatter schema before applying any edits.
module format_config
    use termination, only: exit_status
    use iso_fortran_env, only: error_unit
    use preprocessing, only: read_source
    use paths, only: canonical, lower, exclusions, filter
    use cli_arguments, only: argument
    use cli_help, only: usage
    use conditions, only: identifier
    use format_rules, only: policy, rules, commas, assignment, indentation, trailing, blank_lines
    use format_rules, only: declaration_gap, concat_gap, keyword_case, split_calls
    use format_rules, only: expand_tabs, continuation_indent
    use format_rules, only: paren_gap, named_gap
    use format_rules, only: logical_case, identifier_case
    use format_rules, only: split_declarations, split_arguments
    use format_rules, only: protected_unit
    implicit none
    private
    public :: configure, format_option
contains
    subroutine select_rules(names,selected)
        character(*), intent(in) :: names
        logical, intent(inout) :: selected(:)
        character(:), allocatable :: name
        integer :: first,last
        first = 1
        do
            last = index(names(first:),',')+first-1
            if (last < first) last = len(names)+1
            name = trim(adjustl(names(first:last-1)))
            if (.not. any(rules == name)) then
                write(error_unit,'(a)') 'flint format: unknown rule: '//name
                call exit_status(2)
            end if
            selected = selected .or. rules == name
            if (last > len(names)) exit
            first = last+1
        end do
    end subroutine

    logical function format_option(option,first,n,style,config_file) result(handled)
        integer, intent(inout) :: first
        integer, intent(in) :: n
        type(policy), intent(inout) :: style
        character(:), allocatable, intent(inout) :: config_file
        character(*), intent(in) :: option
        character(:), allocatable :: key,item
        integer :: pos
        handled = .true.
        pos = index(option,'=')
        key = option
        if (pos > 0) key = option(:pos-1)
        select case (key)
        case ('--only','--skip','--exclude-function','--config','--explain')
            if (pos > 0) then
                item = option(pos+1:)
            else
                first = first+1
                if (first > n) call usage('format')
                item = argument(first)
            end if
            select case (key)
            case ('--explain')
                select case(item)
                include 'explanations.inc'
                case default
                    write(error_unit,'(a)') 'Unknown rule: '//item//'. Use --list-rules to see available rules.'
                    call exit_status(2)
                end select
                stop
            case ('--config')
                config_file=item
            case ('--only')
                call select_rules(item,style%only)
            case ('--skip')
                call select_rules(item,style%skip)
            case ('--exclude-function')
                if (len(item) == 0 .or. identifier(item) /= len(item)) call usage('format')
                if (.not. allocated(style%excluded)) style%excluded = ','
                style%excluded = style%excluded//lower(item)//','
            end select
            return
        end select
        select case (option)
        case ('--list-rules')
            do pos = 1,size(rules)
                print '(a)',trim(rules(pos))
            end do
            stop
        case ('--diff')
            style%diff = .true.
        case ('--write')
            style%write_file = .true.
        case ('--strict','--no-strict')
            style%strict_set=.true.
            style%strict = option == '--strict'
        case ('--do-controls','--no-do-controls')
            style%controls_set=.true.
            style%controls = option == '--do-controls'
        case default
            handled = .false.
        end select
    end function

    subroutine configure(opts,explicit,cli)
        type(policy), intent(inout) :: opts
        character(:), allocatable, intent(in) :: explicit
        type(exclusions), intent(in) :: cli
        type(exclusions) :: omit
        character(:), allocatable :: dir,path
        character, allocatable :: bytes(:)
        logical :: exists
        if (allocated(explicit)) then
            path=canonical(explicit)
            if (len(path)==0) then
                write(error_unit,'(a)') 'Cannot open configuration: '//explicit
                call exit_status(2)
            end if
        else
            dir=canonical('.')
            do while(len(dir)>0)
                inquire(file=dir//'/flint.toml',exist=exists)
                if (exists) then
                    path=canonical(dir//'/flint.toml')
                    exit
                end if
                if (dir=='/') exit
                dir=dir(:max(1,index(dir,'/',back=.true.)-1))
            end do
        end if
        ! Preserve diagnostic-only trailing whitespace for existing configs.
        ! An explicit project fix policy below takes precedence over --only.
        opts%fix(trailing)=opts%only(trailing)
        opts%fix(indentation)=opts%only(indentation)
        if (allocated(path)) then
            call read_source(path,bytes)
            if (.not.allocated(bytes)) call exit_status(2)
            call parse(path,transfer(bytes,repeat(' ',size(bytes))),opts,omit)
        end if
        if (any(opts%only)) opts%enabled=opts%only
        opts%enabled=opts%enabled.and..not.opts%skip
        if (opts%continuation==0) opts%continuation=2*opts%width
        if (opts%declaration==0) opts%declaration=opts%width
        if (allocated(cli%paths)) then
            call filter(cli)
        else
            call filter(omit)
        end if
    end subroutine

    subroutine parse(path,input,opts,omit)
        character(*), intent(in) :: path,input
        type(policy), intent(inout) :: opts
        type(exclusions), intent(inout) :: omit
        character, parameter :: lf=achar(10),tab=achar(9),slash=achar(92)
        character(:), allocatable :: src,seen,dir
        integer, parameter :: root=-1,format_table=0,unused=0,implicit_parent=1,dotted=2,declared=3,inline=4
        integer :: state(0:size(rules)),scope,p,n,line
        state=unused
        p=1
        line=1
        call normalize()
        scope=root
        seen=lf
        dir=path(:index(path,'/',back=.true.))
        do
            call spaces(.true.)
            if (p>n) exit
            if (src(p:p)=='[') then
                p=p+1
                scope=child(root,key_part())
                if (state(scope)==inline) call fail('cannot extend inline table')
                if (src(p:p)=='.') then
                    if (state(scope)==unused) state(scope)=implicit_parent
                    p=p+1
                    scope=child(scope,key_part())
                end if
                if (state(scope)>implicit_parent) call fail('duplicate table')
                state(scope)=declared
                call expect(']')
            else
                call pair(scope)
            end if
            call spaces(.false.)
            if (src(p:p)/=lf) call fail('unexpected text after statement')
        end do
    contains
        include 'toml.inc'

        integer function child(parent,name) result(r)
            integer, intent(in) :: parent
            character(*), intent(in) :: name
            if (parent==root) then
                if (name/='format'.or.len(name)/=6) call fail('expected format table')
                r=format_table
            else
                r=findloc(rules,name,dim=1)
                if (r==0.or.len_trim(name)/=len(name)) call fail('unknown rule: '//name)
            end if
        end function

        ! A dotted key may share a prefix with another dotted key, but
        ! cannot reopen an explicit or inline table. Only [format.rule]
        ! permits a later explicit declaration of its parent [format].
        recursive subroutine pair(parent)
            integer, intent(in) :: parent
            integer :: r,num
            logical :: flag
            character(:), allocatable :: name,key
            name=key_part()
            if (parent==root.or.(parent==format_table.and.name/='rules'.and.name/='exclude'.and.name/='protect')) then
                r=child(parent,name)
                if (src(p:p)=='.') then
                    if (state(r)>=declared) call fail('cannot redefine table: '//name)
                    state(r)=dotted
                    p=p+1
                    call pair(r)
                    return
                end if
                if (state(r)/=unused) call fail('duplicate table: '//name)
                state(r)=inline
                call expect('=')
                call spaces(.false.)
                call expect('{')
                call spaces(.false.)
                if (src(p:p)/='}') then
                    do
                        call pair(r)
                        call spaces(.false.)
                        if (src(p:p)=='}') exit
                        call expect(',')
                    end do
                end if
                call expect('}')
                return
            end if
            r=parent
            if (len_trim(name)/=len(name)) call fail('unknown option: '//name)
            key='format.'//name
            if (r>0) key='format.'//trim(rules(r))//'.'//name
            if (index(seen,lf//key//lf)>0) call fail('duplicate key: '//key)
            seen=seen//key//lf
            call expect('=')
            call spaces(.false.)
            select case(name)
            case ('rules','exclude','protect','excluded-functions')
                if (r/=merge(commas,0,name=='excluded-functions')) call fail('invalid option: '//key)
                call list(name)
            case ('strict','do-controls','module-contents','fix','compact','uppercase', &
                  'indent-cases','flush-labels','align-open')
                if ((name=='indent-cases'.or.name=='flush-labels').and.r/=indentation) call fail('invalid option: '//key)
                if (name=='align-open'.and.r/=continuation_indent) call fail('invalid option: '//key)
                if (name=='uppercase'.and.r/=keyword_case.and.(r<logical_case.or.r>identifier_case)) &
                    call fail('invalid option: '//key)
                if (name=='strict'.and.(r<assignment.or.r>indentation).and. &
                    (r<declaration_gap.or.r>concat_gap).and.(r<paren_gap.or.r>named_gap)) call fail('invalid option: '//key)
                if (name=='compact'.and.(r<declaration_gap.or.r>concat_gap).and.(r<paren_gap.or.r>named_gap)) &
                    call fail('invalid option: '//key)
                if (name=='do-controls'.and.r/=assignment) call fail('invalid option: '//key)
                if (name=='module-contents'.and.r/=indentation) call fail('invalid option: '//key)
                if (name=='fix'.and.r<blank_lines.and.r/=indentation.and.r/=trailing.and.(r<1.or.r>commas)) &
                    call fail('invalid option: '//key)
                flag=index(src(p:),'true')==1
                if (.not.flag.and.index(src(p:),'false')/=1) call fail('expected boolean: '//key)
                p=p+merge(4,5,flag)
                if (name=='strict'.and..not.opts%strict_set) opts%strict(r)=flag
                if (name=='do-controls'.and..not.opts%controls_set) opts%controls=flag
                if (name=='module-contents') opts%module_contents=flag
                if (name=='fix') opts%fix(r)=flag
                if (name=='compact') opts%compact(r)=flag
                if (name=='uppercase') opts%uppercase(r)=flag
                if (name=='indent-cases') opts%indent_cases=flag
                if (name=='flush-labels') opts%flush_labels=flag
                if (name=='align-open') opts%align_open=flag
            case ('max')
                if (r/=blank_lines) call fail('invalid option: '//key)
                if (src(p:p)=='0'.and.index('box',src(p+1:p+1))==0) then
                    opts%max_blank_lines=0
                    p=p+1
                else
                    opts%max_blank_lines=positive_integer()
                end if
            case ('width','continuation-width','declaration-continuation-width')
                if (r==expand_tabs.and.name=='width') then
                    opts%tab_width=positive_integer()
                    if (opts%tab_width>132) call fail('tab width exceeds 132')
                    return
                end if
                if ((r==split_calls.or.(r>=split_declarations.and.r<=split_arguments)).and.name=='width') then
                    opts%wrap_width(r)=positive_integer()
                    if (opts%wrap_width(r)>132) call fail('wrap width exceeds 132')
                    return
                end if
                if (r/=indentation) call fail('invalid option: '//key)
                num=positive_integer()
                if (name=='width') opts%width=num
                if (name=='continuation-width') opts%continuation=num
                if (name=='declaration-continuation-width') opts%declaration=num
            case default
                call fail('unknown option: '//key)
            end select
        end subroutine

        subroutine fail(message)
            character(*), intent(in) :: message
            write(error_unit,'(a,i0,a)') path//':',line,': '//message
            call exit_status(2)
        end subroutine
        subroutine expect(c)
            character, intent(in) :: c
            if (p>n) call fail('unexpected end of file')
            if (src(p:p)/=c) call fail('expected '//c)
            p=p+1
        end subroutine
        subroutine spaces(multiline)
            logical, intent(in) :: multiline
            do while(p<=n)
                if (src(p:p)=='#') p=p+index(src(p:),lf)-1
                if (src(p:p)==lf.and.multiline) then
                    line=line+1
                else if (src(p:p)/=' '.and.src(p:p)/=tab) then
                    exit
                end if
                p=p+1
            end do
        end subroutine
        subroutine protect(value)
            character(*), intent(in) :: value
            character(:), allocatable :: file,unit
            type(protected_unit), allocatable :: entries(:)
            integer :: colon,count
            colon=index(value,':',back=.true.)
            if (colon<=1.or.colon==len(value).or.index(value,achar(0))/=0) &
                call fail('expected file:unit in format.protect')
            unit=lower(value(colon+1:))
            if (identifier(unit)/=len(unit)) call fail('invalid protected unit: '//unit)
            file=value(:colon-1)
            if (file(1:1)/='/') file=dir//file
            file=canonical(file)
            if (len(file)==0) call fail('cannot resolve protected file: '//value(:colon-1))
            count=0
            if (allocated(opts%protect)) count=size(opts%protect)
            allocate(entries(count+1))
            if (count>0) entries(:count)=opts%protect
            entries(count+1)=protected_unit(file,unit)
            call move_alloc(entries,opts%protect)
        end subroutine

        subroutine list(name)
            character(*), intent(in) :: name
            character(:), allocatable :: value,excluded
            call expect('[')
            if (name=='rules') opts%enabled=.false.
            excluded=','
            do
                call spaces(.true.)
                if (p>n) call fail('unterminated list')
                if (src(p:p)==']') exit
                value=quoted(.true.)
                if (len(value)==0) call fail('empty string in '//name)
                select case(name)
                case ('rules')
                    if (len_trim(value)/=len(value).or..not.any(rules==value)) call fail('unknown rule: '//value)
                    opts%enabled=opts%enabled.or.rules==value
                case ('exclude')
                    if (index(value,achar(0))/=0) call fail('NUL in path')
                    if (value(1:1)/='/') value=dir//value
                    call omit%add(value)
                case ('protect')
                    call protect(value)
                case ('excluded-functions')
                    if (index(value,',')==0) excluded=excluded//lower(value)//','
                end select
                call spaces(.true.)
                if (p>n) call fail('unterminated list')
                if (src(p:p)==']') exit
                call expect(',')
            end do
            p=p+1
            if (name=='excluded-functions'.and..not.allocated(opts%excluded)) opts%excluded=excluded
        end subroutine
    end subroutine
end module
