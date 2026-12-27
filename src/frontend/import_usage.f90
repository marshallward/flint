! Absence of a local spelling is useful evidence for review. Retain
! uncertain matches (including shadowing) rather than assuming a binding.
module import_usage
    use flint_semantics, only: semantic_index
    use flint_statements, only: stmt_use, stmt_module, stmt_submodule
    use flint_lexical, only: lexical_form, describe_atom, name_rule
    use project_names, only: names
    use bulk_scanner, only: lower
    use declarations, only: spelling
    implicit none
    private
    public :: usage_index
    type usage_index
        private
        type(names), allocatable :: mentions(:)
        logical, allocatable :: scanned(:)
    contains
        procedure :: unused
    end type
contains
    logical function unused(self,idx,scope,name)
        class(usage_index), intent(inout) :: self
        type(semantic_index), intent(in) :: idx
        integer, intent(in) :: scope
        character(*), intent(in) :: name
        integer :: last
        unused=.false.
        if (scope==0) return
        last=idx%scopes(scope)%closing
        if (last<=0) return
        if (any(idx%scopes(scope)%kind==[stmt_module,stmt_submodule])) then
            if (.not.associated(idx%lookup)) return
            if (idx%lookup%exposed_import(idx%context,scope,name)) return
        end if
        if (.not.allocated(self%scanned)) then
            allocate(self%scanned(ubound(idx%scopes,1)),source=.false.)
            allocate(self%mentions(size(self%scanned)))
        end if
        if (.not.self%scanned(scope)) then
            call collect(idx,scope,last,self%mentions(scope))
            self%scanned(scope)=.true.
        end if
        unused=.not.self%mentions(scope)%has(lower(name))
    end function

    subroutine collect(idx,scope,last,seen)
        type(semantic_index), intent(in) :: idx
        integer, intent(in) :: scope,last
        type(names), intent(inout) :: seen
        type(lexical_form) :: form
        character(:), allocatable :: word
        integer :: s,t,first
        ! A headerless main program has a synthetic opening after the
        ! physical statements. Its first token still marks the scope.
        associate(v=>idx%context)
            first=scope
            if (scope>last) first=findloc(v%stmt,idx%scopes(scope)%code-1,dim=1)
            do s=max(1,first),last
                if (idx%scopes(s)%kind==stmt_use) cycle
                do t=v%stmt(s)+1,v%stmt(s+1)
                    call describe_atom(v%text,v%lo,v%hi,t,v%stmt(s+1),form)
                    if (form%rule==name_rule) then
                        if (t>v%stmt(s)+1) then
                            if (spelling(v%text,v%lo,v%hi,t-1)=='%') cycle
                        end if
                        call seen%add(lower(idx%spelling(t)))
                    else
                        ! A kind parameter can be embedded in a literal.
                        associate(k=>form%kind_param)
                            if (k%token==0) cycle
                            word=idx%spelling(k%token)
                            call seen%add(lower(word(k%first:k%last)))
                        end associate
                    end if
                end do
            end do
        end associate
    end subroutine
end module import_usage
