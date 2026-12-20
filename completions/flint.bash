_flint() {
    local cur=${COMP_WORDS[COMP_CWORD]} word prefix= flag
    local -a args=("${COMP_WORDS[@]:1:COMP_CWORD-1}")
    COMPREPLY=()
    type -P -- "${COMP_WORDS[0]}" >/dev/null || return 0

    # Bash normally splits --option=value into three words at '='.
    if [[ $cur == = && $COMP_CWORD -gt 1 ]]; then
        cur=
    elif [[ ${COMP_WORDS[COMP_CWORD-1]} == = && $COMP_CWORD -gt 2 ]]; then
        unset 'args[COMP_CWORD-2]'
    fi

    while IFS= read -r word; do
        case $word in
            :files|:dirs)
                flag=-f
                [[ $word == :dirs ]] && flag=-d
                if [[ $cur == --*=* ]]; then
                    prefix=${cur%%=*}=
                    cur=${cur#*=}
                fi
                compopt -o filenames 2>/dev/null || :
                while IFS= read -r word; do
                    COMPREPLY+=("$prefix$word")
                done < <(compgen "$flag" -- "$cur")
                ;;
            *) COMPREPLY+=("$word") ;;
        esac
    done < <(command "${COMP_WORDS[0]}" completion -- "${args[@]}" "$cur")
}

complete -F _flint flint
