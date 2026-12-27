! Keep the position of each dummy. Zero denotes a reference or a slot
! that cannot be assessed, including alternate returns.
submodule (flint_semantics) argument_usage
    use declarations, only: word=>spelling, same_name
    use declared_types, only: entity_ref
    use attribute_objects, only: object_list, attribute_object, read_objects
    use flint_statements, only: stmt_function, stmt_subroutine, stmt_interface, stmt_end, stmt_use, &
        stmt_declaration, stmt_optional, stmt_intent, stmt_value, stmt_external, stmt_contiguous, &
        stmt_volatile, stmt_asynchronous, stmt_allocatable, stmt_codimension, stmt_dimension, stmt_pointer, stmt_target
    implicit none
contains
    module procedure unused_arguments
        type(header_spec) :: h
        type(object_list) :: objects
        type(attribute_object) :: object
        type(entity_ref) :: ref
        type(procedure_interface), pointer :: sig
        integer :: opening,shift,last,i,j,t,k,first,finish,owner
        logical, allocatable :: omit(:)

        allocate(tokens(0))
        if (present(intents)) allocate(intents(0))
        if (.not.self%trees.or.s<1.or.s>self%count()) return
        call self%translate(s,opening,shift)
        if (opening<=0) return
        associate(v=>self%context,st=>self%scopes)
            if (.not.any(st(opening)%kind==[stmt_subroutine,stmt_function])) return
            if (st(st(opening)%scope)%kind==stmt_interface) return
            last=st(opening)%closing
            if (last<=opening) return
            call read_header(v,st,opening,h)
            if (.not.h%complete.or.h%arguments%first==0) return
            tokens=[(t,t=h%arguments%first+1,h%arguments%last-1,2)]
            if (present(intents)) then
                intents=[(intent_unspecified,j=1,size(tokens))]
                if (associated(self%lookup)) then
                    sig=>self%lookup%signature(self%lookup%scope_owner(v,opening))
                else
                    sig=>self%names%signature(opening)
                end if
                if (associated(sig)) then
                    if (allocated(sig%dummy)) then
                        if (size(sig%dummy)==size(tokens)) intents=sig%dummy%intent
                    end if
                end if
            end if
            do j=1,size(tokens)
                if (v%hash(tokens(j))==0) tokens(j)=0
            end do
            if (.not.any(tokens>0)) return
            allocate(omit(v%stmt(opening)+1:v%stmt(last)),source=.false.)
            do i=opening,last-1
                owner=st(i)%scope
                first=st(i)%code
                finish=v%stmt(i+1)
                if (first>finish) cycle
                select case(st(i)%kind)
                case(stmt_function,stmt_subroutine)
                    ! A function prefix may refer to a dummy in its length.
                    owner=i
                    finish=st(i)%name-2
                case(stmt_end,stmt_interface,stmt_use,stmt_intent,stmt_optional,stmt_value,stmt_external, &
                     stmt_contiguous,stmt_volatile,stmt_asynchronous)
                    cycle
                case(stmt_declaration)
                    associate(d=>st(i)%decl)
                        do k=1,size(d%entities)
                            omit(d%entities(k)%tokens%first)=.true.
                        end do
                        if (allocated(d%attributes)) then
                            do k=1,size(d%attributes)
                                associate(a=>d%attributes(k))
                                    omit(a%first)=.true.
                                    if (a%kind==attr_intent) omit(a%first:a%last)=.true.
                                end associate
                            end do
                        end if
                    end associate
                    first=first+1
                case(stmt_dimension,stmt_allocatable,stmt_codimension,stmt_pointer,stmt_target)
                    objects=read_objects(v,st(i),i)
                    do while(objects%next(v,object))
                        omit(object%name)=.true.
                    end do
                    first=first+1
                end select
                do t=first,finish
                    if (omit(t).or.v%hash(t)==0) cycle
                    do j=1,size(tokens)
                        if (tokens(j)==0) cycle
                        if (.not.same_name(v%text,v%lo,v%hi,v%hash,t,tokens(j))) cycle
                        if (t>v%stmt(i)+1) then
                            if (word(v%text,v%lo,v%hi,t-1)=='%') cycle
                            if (t<finish) then
                                if (word(v%text,v%lo,v%hi,t+1)=='='.and.keyword(t,v%stmt(i)+1)) cycle
                            end if
                        end if
                        if (owner/=opening) then
                            ref=self%names%find(v%text,v%lo,v%hi,v%hash,t,owner,.true.)
                            if (ref%scope/=0.and.ref%scope/=opening) cycle
                        end if
                        tokens(j)=0
                    end do
                end do
                if (.not.any(tokens>0)) return
            end do
        end associate
    contains
        ! A keyword belongs to a named group (CALL, function or I/O).
        ! The index in an implied DO, e.g. (1,i=1,n), is a definition.
        logical function keyword(token,start)
            integer, intent(in) :: token,start
            integer :: p,depth
            keyword=.false.
            associate(view=>self%context)
                if (.not.any(word(view%text,view%lo,view%hi,token-1)==['(', ','])) return
                depth=0
                do p=token-1,start+1,-1
                    select case(word(view%text,view%lo,view%hi,p))
                    case(')')
                        depth=depth+1
                    case('(')
                        if (depth==0) then
                            keyword=view%hash(p-1)/=0
                            return
                        end if
                        depth=depth-1
                    end select
                end do
            end associate
        end function
    end procedure
end submodule argument_usage
