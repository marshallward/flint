! Navigation command names and their corresponding project visitor modes.
module project_queries
    implicit none
    private
    integer, parameter, public :: query_calls = 1, query_callers = 2, query_uses = 3, query_extends = 4
    character(7), parameter, public :: query_label(*) = [character(7) :: 'calls','callers','uses','extends']
end module project_queries
