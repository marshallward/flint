! Feature history and project policy are independent of recognition.
! Years denote editions (including the informal names F90 and F95).
module flint_standards
    use control_syntax, only: loop_control, read_loop, goto_spec, read_goto, control_header, read_control
    use flint_lexical, only: lexical_form, describe_atom, name_rule
    use flint_semantics, only: semantic_index, concurrent_header, region_list, format_spec
    use flint_semantics, only: fmt_h, fmt_unlimited, fmt_ex, fmt_at, fmt_lz, fmt_lzs, fmt_lzp
    use expressions, only: expression_tree, read_expression, conditional_node, positive, negative
    use expressions, only: power, multiply, divide, add_op => add, subtract
    use expressions, only: image_node, stat_node, team_node, team_number_node, notify_node, multiple_node, multiple_triplet_node
    use declarations, only: spelling
    use flint_roles, only: role_argument, role_loop_variable, role_quiet
    use flint_statements, only: stmt_allocate, stmt_arithmetic_if, stmt_assign, stmt_associate, stmt_block, &
        stmt_block_data, stmt_change, stmt_common, stmt_continue, stmt_critical, stmt_data, stmt_declaration, stmt_do, &
        stmt_end_construct, stmt_entry, stmt_enum, stmt_enumeration, stmt_equivalence, stmt_error_stop, &
        stmt_event_post, stmt_event_wait, stmt_fail_image, stmt_flush, stmt_forall, stmt_forall_stmt, stmt_form_team, &
        stmt_format, stmt_goto, stmt_label, stmt_lock, stmt_module, stmt_notify_wait, stmt_pause, stmt_select, &
        stmt_stop, stmt_submodule, stmt_sync_all, stmt_sync_images, stmt_sync_memory, stmt_sync_team, stmt_unlock, &
        stmt_wait, stmt_where, stmt_where_stmt
    implicit none
    private
    public :: language_profile, feature, catalog, feature_list, collect_features

    type feature
        character(24) :: name
        integer :: introduced,obsolescent=0,deleted=0
    end type
    ! Sources and scope of each group: docs/grammar.rst.
    type(feature), parameter :: catalog(*)=[ &
        feature('pause',1966,1990,1995),feature('assign',1966,1990,1995), &
        feature('assigned-goto',1966,1990,1995),feature('arithmetic-if',1966,1990,2018), &
        feature('nonblock-do',1966,1990,2018),feature('label-do',1966,2018), &
        feature('computed-goto',1966,1995),feature('fixed-form',1966,1995), &
        feature('common',1966,2018),feature('equivalence',1966,2018),feature('block-data',1966,2018), &
        feature('character-star',1977,1995),feature('entry',1977,2008), &
        feature('free-form',1990),feature('where',1990),feature('select-case',1990),feature('module',1990), &
        feature('forall',1995,2018),feature('associate',2003),feature('select-type',2003), &
        feature('enum',2003),feature('flush',2003),feature('wait',2003), &
        feature('do-concurrent',2008),feature('typed-forall',2008),feature('block',2008), &
        feature('submodule',2008),feature('critical',2008),feature('error-stop',2008), &
        feature('sync-all',2008),feature('sync-images',2008),feature('sync-memory',2008), &
        feature('lock',2008),feature('unlock',2008), &
        feature('locality',2018),feature('select-rank',2018),feature('change-team',2018), &
        feature('form-team',2018),feature('sync-team',2018),feature('event-post',2018), &
        feature('event-wait',2018),feature('fail-image',2018),feature('quiet',2018), &
        feature('conditional',2023), &
        feature('reduce-locality',2023),feature('notify-wait',2023),feature('enumeration',2023), &
        feature('typeof',2023),feature('classof',2023), &
        feature('long-name',2003),feature('boz-literal',1990),feature('literal-kind',1990), &
        feature('image-selector',2008),feature('image-stat',2018),feature('image-team',2018), &
        feature('image-team-number',2018),feature('image-notify',2023),feature('multiple-subscript',2023), &
        feature('coarray-spec',2008),feature('allocate-coarray',2008), &
        feature('format-h',1966,1990,1995),feature('unlimited-format',2008),feature('format-ex',2018), &
        feature('format-at',2023),feature('format-leading-zero',2023),feature('typed-data-index',2018), &
        feature('consecutive-operators',0)]

    type language_profile
        private
        integer :: year=2023
        integer :: override(size(catalog))=0
    contains
        procedure :: select_standard
        procedure :: set_feature
        procedure :: status
        procedure :: permits
    end type
    type feature_use
        integer :: id,token
    end type
    type feature_list
        integer :: count=0
        type(feature_use), allocatable :: items(:)
    end type
contains
    subroutine select_standard(self,name,ok)
        class(language_profile), intent(inout) :: self
        character(*), intent(in) :: name
        logical, intent(out) :: ok
        integer, parameter :: years(*)=[1966,1977,1990,1995,2003,2008,2018,2023]
        character(5), parameter :: labels(*)=[character(5)::'f66','f77','f90','f95','f2003','f2008','f2018','f2023']
        integer :: i
        ok=.false.
        do i=1,size(labels)
            if (name/=labels(i)) cycle
            self%year=years(i)
            ok=.true.
            return
        end do
    end subroutine

    subroutine set_feature(self,name,enabled,ok)
        class(language_profile), intent(inout) :: self
        character(*), intent(in) :: name
        logical, intent(in) :: enabled
        logical, intent(out) :: ok
        integer :: i
        ok=.false.
        do i=1,size(catalog)
            if (catalog(i)%name/=name) cycle
            self%override(i)=merge(1,-1,enabled)
            ok=.true.
            return
        end do
    end subroutine

    function status(self,id) result(label)
        class(language_profile), intent(in) :: self
        integer, intent(in) :: id
        character(16) :: label
        type(feature) :: f
        f=catalog(id)
        label='standard'
        if (f%introduced==0) label='extension'
        if (self%year<f%introduced) label='not-introduced'
        if (f%obsolescent/=0.and.self%year>=f%obsolescent) label='obsolescent'
        if (f%deleted/=0.and.self%year>=f%deleted) label='deleted'
    end function

    logical function permits(self,id)
        class(language_profile), intent(in) :: self
        integer, intent(in) :: id
        if (self%override(id)/=0) then
            permits=self%override(id)>0
        else
            permits=catalog(id)%introduced/=0.and.self%year>=catalog(id)%introduced.and. &
                (catalog(id)%deleted==0.or.self%year<catalog(id)%deleted)
        end if
    end function

    subroutine collect_features(idx,s,list)
        type(semantic_index), intent(in) :: idx
        integer, intent(in) :: s
        type(feature_list), intent(inout) :: list
        type(loop_control) :: loop
        type(goto_spec) :: jump
        type(control_header) :: header
        type(concurrent_header) :: h
        type(format_spec) :: fmt
        type(region_list) :: regions
        type(expression_tree) :: tree
        type(lexical_form) :: atom
        integer :: kind
        integer :: p,q,last,i,terminal,t
        list%count=0
        associate(v=>idx%file%source%index%view,item=>idx%items(s))
            p=item%code
            last=v%stmt(s+1)
            if (p>last) return
            if (s==1) then
                if (idx%file%source%index%fixed) then
                    call add('fixed-form',p)
                else
                    call add('free-form',p)
                end if
            end if
            ! Avoid scanning ordinary short names and unkinded numbers twice.
            if (item%kind /= stmt_format) then
                i=p
                do while(i<=last)
                    associate(a=>v%text(v%lo(i)+1:v%hi(i)))
                        if (size(a)>31.or.any(a=='_').or.index('bBoOzZ.',a(1))/=0) then
                            call describe_atom(v%text,v%lo,v%hi,i,last,atom)
                            if (atom%rule==name_rule.and.size(a)>31.and.size(a)<=63.and..not.atom%extension) &
                                call add('long-name',i)
                            if (atom%rule/=0.and.atom%radix/=0) call add('boz-literal',i)
                            if (atom%rule/=0.and.atom%kind_param%token/=0) call add('literal-kind',i)
                            i=atom%last
                        end if
                    end associate
                    i=i+1
                end do
            end if
            kind=item%kind
            if (item%action /= 0 .and. kind /= stmt_forall_stmt .and. kind /= stmt_where_stmt) then
                p=item%action
                kind = item%action_kind
            end if
            select case(kind)
            case (stmt_format)
                call idx%format(s,fmt)
                if (.not.fmt%complete) return
                q=1
                do i=1,fmt%count
                    do while(fmt%starts(q+1)<=fmt%items(i)%chars%first)
                        q=q+1
                    end do
                    t=fmt%first_token+q-1
                    select case(fmt%items(i)%code)
                    case (fmt_h)
                        call add('format-h',t)
                    case (fmt_unlimited)
                        call add('unlimited-format',t)
                    case (fmt_ex)
                        call add('format-ex',t)
                    case (fmt_at)
                        call add('format-at',t)
                    case (fmt_lz,fmt_lzs,fmt_lzp)
                        call add('format-leading-zero',t)
                    end select
                end do
                return
            case (stmt_do, stmt_forall, stmt_forall_stmt)
                if (kind == stmt_do) then
                    loop = read_loop(v,p,last)
                    q = loop%label
                    if (q /= 0) then
                        terminal = item%closing
                        if (terminal > 0) then
                            if (idx%items(terminal)%shared_terminal .or. &
                                (idx%items(terminal)%kind /= stmt_continue .and. &
                                 idx%items(terminal)%kind /= stmt_end_construct)) then
                                call add('nonblock-do',q)
                                return
                            end if
                        end if
                        call add('label-do',q)
                    end if
                else
                    call add('forall',p)
                end if
                call idx%concurrent(s,h)
                if (h%tokens%first==0) return
                if (kind == stmt_do) call add('do-concurrent', h%tokens%first-1)
                if (.not.h%complete) return
                if (kind /= stmt_do .and. h%integer_spec%first /= 0) call add('typed-forall', h%integer_spec%first)
                do i=1,size(h%locality)
                    q=h%locality(i)%keyword
                    if (h%locality(i)%operation/=0) then
                        call add('reduce-locality',q)
                    else
                        call add('locality',q)
                    end if
                end do
            case (stmt_goto)
                jump = read_goto(v,p,last)
                if (jump%index%first /= 0) call add('computed-goto',p)
                if (jump%variable /= 0) call add('assigned-goto',p)
            case (stmt_select)
                header = read_control(v,kind,p,last)
                select case (header%rule)
                case (1155)
                    call add('select-type',p)
                case (1143)
                    call add('select-case',p)
                case (1151)
                    call add('select-rank',p)
                end select
            case (stmt_declaration)
                select case(word(p))
                case ('character')
                    if (p<last) then
                        if (word(p+1)=='*') call add('character-star',p)
                    end if
                case ('typeof','classof')
                    call add(word(p),p)
                end select
            case (stmt_where, stmt_where_stmt)
                call add('where',p)
            case (stmt_change)
                call add('change-team',p)
            case (stmt_pause, stmt_assign, stmt_arithmetic_if, stmt_common, stmt_equivalence, stmt_block_data, &
                  stmt_entry, stmt_module, stmt_associate, stmt_enum, stmt_flush, stmt_wait, stmt_block, &
                  stmt_submodule, stmt_critical, stmt_error_stop, stmt_sync_all, stmt_sync_images, stmt_sync_memory, &
                  stmt_lock, stmt_unlock, stmt_form_team, stmt_sync_team, stmt_event_post, stmt_event_wait, &
                  stmt_fail_image, stmt_notify_wait, stmt_enumeration)
                call add(stmt_label(kind), p)
            end select
            ! Punctuation is only a filter; require a parsed node to
            ! distinguish selectors from constructors and coshapes.
            do i=item%code,last
                if (v%hi(i)-v%lo(i)/=1) cycle
                if (index('?[@',v%text(v%hi(i)))/=0) exit
                if (i>item%code.and.index('+-',v%text(v%hi(i)))/=0) then
                    if (index('+-*/',v%text(v%hi(i-1)))/=0) exit
                end if
            end do
            if (i > last .and. kind /= stmt_stop .and. kind /= stmt_error_stop .and. kind /= stmt_data) return
            call idx%regions(s,regions,access=.true.)
            do i=1,regions%ncoshapes
                if (.not.regions%coshapes(i)%complete) cycle
                if (kind == stmt_allocate) then
                    call add('allocate-coarray',regions%coshapes(i)%tokens%first)
                else
                    call add('coarray-spec',regions%coshapes(i)%tokens%first)
                end if
            end do
            do i=1,regions%count
                associate(r=>regions%items(i))
                    if (r%role == role_quiet) call add('quiet',r%tokens%first-2)
                    if (kind == stmt_data .and. r%role == role_loop_variable) then
                        if (word(r%tokens%first-1)=='::') call add('typed-data-index',r%tokens%first)
                    end if
                    call read_expression(v,r%tokens,tree,argument=r%role == role_argument)
                    if (tree%root==0) cycle
                    do q=1,tree%count
                        associate(node=>tree%nodes(q))
                            select case(node%kind)
                            case (positive,negative)
                                if (node%parent==0) cycle
                                associate(parent=>tree%nodes(node%parent))
                                    if (parent%token+1/=node%token) cycle
                                    select case(parent%kind)
                                    case (positive,negative,power,multiply,divide,add_op,subtract)
                                        call add('consecutive-operators',node%token)
                                    end select
                                end associate
                            case (conditional_node)
                                call add('conditional',node%token)
                            case (image_node)
                                call add('image-selector',node%token)
                            case (stat_node)
                                call add('image-stat',node%token)
                            case (team_node)
                                call add('image-team',node%token)
                            case (team_number_node)
                                call add('image-team-number',node%token)
                            case (notify_node)
                                call add('image-notify',node%token)
                            case (multiple_node,multiple_triplet_node)
                                call add('multiple-subscript',node%token)
                            end select
                        end associate
                    end do
                end associate
            end do
        end associate
    contains
        function word(t) result(w)
            integer, intent(in) :: t
            character(16) :: w
            associate(v=>idx%file%source%index%view)
                w=spelling(v%text,v%lo,v%hi,t)
            end associate
        end function

        subroutine add(name,t)
            character(*), intent(in) :: name
            integer, intent(in) :: t
            type(feature_use), allocatable :: more(:)
            integer :: j
            do j=1,size(catalog)
                if (catalog(j)%name/=name) cycle
                if (.not.allocated(list%items)) allocate(list%items(4))
                if (list%count==size(list%items)) then
                    allocate(more(2*list%count))
                    more(:list%count)=list%items
                    call move_alloc(more,list%items)
                end if
                list%count=list%count+1
                list%items(list%count)=feature_use(j,t)
                return
            end do
        end subroutine
    end subroutine
end module
