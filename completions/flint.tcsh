# Source this file from ~/.tcshrc after adding flint to PATH.
# Let tcsh handle paths and filter lists; ask Flint for names and options.
where flint >& /dev/null
if ( $status == 0 ) then
    complete flint \
        'c/--{include,output,reports}=/d/' \
        'c/--{config,exclude,defer-include}=/f/' \
        'C@*/@f@' \
        'C/-/`set words = ($COMMAND_LINE:x); flint completion -- $words[2-]:q`/' \
        'p/1/`flint completion -- ""`/' \
        'n/docs/`flint completion -- docs ""`/' \
        'C/*,/`set words = ($COMMAND_LINE:x); flint completion -- $words[2-]:q`/' \
        'n/--{only,skip,explain}/`flint format --list-rules`/' \
        'n/--markup/`flint completion -- docs generate --markup ""`/' \
        'n/--call-graphs/`flint completion -- docs generate --call-graphs ""`/' \
        'n/--link-format/`flint completion -- docs generate --link-format ""`/' \
        'n/{-I,-o,--include,--output,--reports}/d/' \
        'p/*/f/'
endif
