module cli_completion
    use cli_arguments, only: argument
    use feature_catalog, only: catalog, standard_labels
    use format_rules, only: rules
    implicit none
    private
    public :: candidates
contains
    ! Shells supply the words before the cursor followed by the current
    ! prefix (possibly empty). Never dispatch or scan a partially typed command.
    ! One candidate per line. File and directory completion stays with the
    ! shell, which knows how to quote paths and continue through directories.
    subroutine candidates(n)
        integer, intent(in) :: n
        character(:), allocatable :: cmd,cur,prev,prefix,options
        integer :: j,pos
        cur=argument(n)
        prefix=''
        if (n==3) then
            if (index(cur,'-')==1) then
                call suggest(cur,prefix,'-h --help --version')
            else
                ! A bare path is also valid input for the default index command.
                call suggest(cur,prefix,'find calls callers hierarchy uses extends macros dependencies coupling complexity cfg '// &
                             'outline index symbols imports effects procedures format docs tag lexemes '// &
                             'definition references inspect rename explain', &
                             fallback=':files')
            end if
            return
        end if
        cmd=argument(3)
        if (cmd=='docs') then
            if (n==4) then
                if (index(cur,'-')==1) then
                    call suggest(cur,prefix,'-h --help')
                else
                    call suggest(cur,prefix,'generate check')
                end if
                return
            end if
            select case(argument(4))
            case ('generate')
                cmd='gendoc'
            case ('check')
                cmd='check-docs'
            case default
                return
            end select
        end if
        select case(cmd)
        case ('find','calls','callers','hierarchy','uses','extends','cfg','definition','references','inspect','rename','explain')
            if (cmd=='rename'.and.n==5) return
            if (n==4) then
                if (index(cur,'-')==1) then
                    if (cmd=='cfg') then
                        call suggest(cur,prefix,'-h --help --unreachable')
                    else
                        call suggest(cur,prefix,'-h --help')
                    end if
                end if
                return
            end if
        end select
        do j=4,n-1
            if (argument(j)=='--') then
                print '(a)',':files'
                return
            end if
        end do
        prev=argument(n-1)
        pos=index(cur,'=')
        if (pos>0.and.index(cur,'--')==1) then
            prev=cur(:pos-1)
            prefix=cur(:pos)
            cur=cur(pos+1:)
        end if
        select case(prev)
        case ('--processor')
            call suggest(cur,prefix,'gfortran standard')
        case ('--cpp-mode')
            call suggest(cur,prefix,'default traditional paste')
        case ('--fixed-line-length')
            call suggest(cur,prefix,'72 132 0')
        case ('--only','--skip','--explain')
            pos=0
            if (prev/='--explain') pos=index(cur,',',back=.true.)
            prefix=prefix//cur(:pos)
            cur=cur(pos+1:)
            do j=1,size(rules)
                call suggest(cur,prefix,trim(rules(j)))
            end do
        case ('--markup')
            call suggest(cur,prefix,'plain rst doxygen')
        case ('--call-graphs')
            call suggest(cur,prefix,'dot d2')
        case ('--std')
            do j=1,size(standard_labels)
                call suggest(cur,prefix,trim(standard_labels(j)))
            end do
        case ('--enable-feature','--disable-feature')
            do j=1,size(catalog)
                call suggest(cur,prefix,trim(catalog(j)%name))
            end do
        case ('--link-format')
            call suggest(cur,prefix,'html')
        case ('--include','-I','--output','-o','--reports','--build-dir')
            print '(a)',':dirs'
        case ('--config','--exclude','--defer-include','--processor-file','--dependency')
            print '(a)',':files'
        case ('-L','--lines','-D','-U','-C','--context','--jobs','-j','--depth','--graph-depth', &
              '--index','--index-title','--source-url','--exclude-function','--external')
            return
        case default
            if (len(prefix)>0) return
            if (index(cur,'-')/=1) then
                print '(a)',':files'
                return
            end if
            options='-h --help --version --standard --no-standard --fixed-form --free-form --exclude --include --cpp -I -D -U'
            options=options//' --fixed-line-length --cpp-mode --openmp --strict-includes'
            select case(cmd)
            case ('format')
                options=options//' --config --only --skip --list-rules --explain --diff --write --strict --no-strict'// &
                    ' --do-controls --no-do-controls --exclude-function'
            case ('find')
                options=options//' --json -C --context'
            case ('calls','callers','hierarchy','extends')
                options=options//' --ascii --depth --json --dependency'
            case ('rename')
                options=options//' --diff --write'
            case ('explain')
                options=options//' --json --dependency --whole --processor --processor-file'// &
                    ' --default-integer-8 --default-real-8 --default-double-8'
            case ('uses','symbols','imports','effects','procedures','definition','references','inspect')
                options=options//' --json --dependency'
                if (cmd=='imports'.or.cmd=='procedures') options=options//' --unused'
                if (cmd=='procedures') options=options//' --unused-arguments'
            case ('macros')
                options='-h --help --version --exclude --json'
            case ('outline')
                options=options//' --ascii --flat'
            case ('index')
                options=options//' --extended --json'
            case ('dependencies')
                options=options//' --make --dot --json --build-dir --external'
            case ('cfg')
                options=options//' --json'
                if (argument(4)/='--unreachable') &
                    options=options//' --dot --dominators --loops --reaching --data-deps --loop-deps --vectorize --unreachable'
                do j=4,n-1
                    if (argument(j)=='--vectorize') options=options//' --candidates --obstacles --detailed --strict-ieee'
                end do
            case ('complexity')
                options=options//' --json'
            case ('coupling')
                options=options//' --json --external --strict'
            case ('tag')
                options=options//' --dependency'
                options=options//' --features --list-features --std --enable-feature --disable-feature --strict'
                options=options//' --processor --processor-file --kind-values --assignments'
                options=options//' -fdefault-integer-8 -fdefault-real-8 -fdefault-double-8'
                options=options//' --json --grammar --expanded --expressions --tree --types --access'// &
                    ' --dependencies --unresolved --compact --ascii -L --lines'
            case ('check-docs')
                options=options//' --arguments --strict --defer-include'
            case ('gendoc')
                options=options//' -o --output -j --jobs --markup --call-graphs --graph-depth --include-private'// &
                    ' --link-format --index --index-title --reports --module-links --source-url'
            end select
            call suggest(cur,prefix,options)
        end select
    end subroutine

    subroutine suggest(cur,prefix,items,fallback)
        character(*), intent(in) :: cur,prefix,items
        character(*), optional, intent(in) :: fallback
        integer :: start,finish
        logical :: matched
        matched=.false.
        start=1
        do while(start<=len(items))
            finish=index(items(start:),' ')+start-2
            if (finish<start) finish=len(items)
            if (index(items(start:finish),cur)==1) then
                print '(a)',prefix//items(start:finish)
                matched=.true.
            end if
            start=finish+2
        end do
        if (.not.matched.and.present(fallback)) print '(a)',fallback
    end subroutine
end module cli_completion
