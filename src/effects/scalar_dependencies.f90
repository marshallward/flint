submodule (data_dependencies) scalar_dependencies
    implicit none
contains
    module procedure scalar_edges
        integer :: i,j,n,k
        do i=1,size(info%barriers)
            j=info%barriers(i)
            nodes(j)%action=j
            nodes(j)%barrier=.true.
        end do
        n=0
        do i=1,size(info%reads)
            associate(r=>info%reads(i))
                n=n+size(r%definitions)+merge(1,0,r%entry)
            end associate
        end do
        if (allocated(info%writes)) then
            do i=1,size(info%writes)
                associate(w=>info%writes(i))
                    n=n+size(w%definitions)+size(w%reads)
                end associate
            end do
        end if
        allocate(edges(n))
        n=0
        do i=1,size(info%reads)
            associate(r=>info%reads(i))
                nodes(r%action)%action=r%action
                if (r%unknown) nodes(r%action)%unknown=.true.
                ! The CFG reserves action 1 for procedure entry.
                if (r%entry) call connect(1)
                do j=1,size(r%definitions)
                    call connect(r%definitions(j))
                end do
            end associate
        end do
        if (allocated(info%writes)) then
            do i=1,size(info%writes)
                associate(w=>info%writes(i))
                    nodes(w%action)%action=w%action
                    nodes(w%action)%order_unknown=w%reads_unknown.or.w%unknown
                    do j=1,size(w%reads)
                        k=w%reads(j)
                        n=n+1
                        edges(n)=data_edge(info%reads(k)%action,w%action,info%reads(k)%token, &
                            w%declaration,w%reads_unknown,'WAR',w%token)
                    end do
                    do j=1,size(w%definitions)
                        n=n+1
                        edges(n)=data_edge(w%definitions(j),w%action,w%token,w%declaration, &
                            w%unknown,'WAW',w%token)
                    end do
                end associate
            end do
        end if
    contains
        subroutine connect(source)
            integer, intent(in) :: source
            nodes(source)%action=source
            n=n+1
            associate(r=>info%reads(i))
                edges(n)=data_edge(source,r%action,r%token,r%declaration,r%unknown)
            end associate
        end subroutine
    end procedure
end submodule scalar_dependencies
