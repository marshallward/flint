function __flint_complete
    set -l words (commandline -opc)
    command -q -- $words[1]; or return
    set -l cur (commandline -ct)
    set -l replies (command $words[1] completion -- $words[2..] "$cur")

    switch "$replies[1]"
        case :files :dirs
            set -l prefix (string match -r -- '^--[^=]*=' "$cur")
            set -l path (string replace -r -- '^--[^=]*=' "" "$cur")
            if test "$replies[1]" = :dirs
                __fish_complete_directories "$path"
            else
                __fish_complete_path "$path"
            end | string replace -r -- '^' "$prefix"
        case "*"
            printf "%s\n" $replies
    end
end

complete -c flint -f -a '(__flint_complete)'
