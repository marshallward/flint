subroutine usage(command,unit)
    character(*), intent(in) :: command
    integer, optional, intent(in) :: unit
    integer :: out
    out=error_unit
    if (present(unit)) out=unit
    select case(command)
    case ('')
        write(out,'(a)') 'Usage: flint COMMAND [OPTIONS] [PATH...]', '', &
            'Explore source', &
            '  find NAME    Search identifiers and component chains', &
            '  definition NAME  Locate a declaration or follow a USE alias', &
            '  references NAME  List sites bound to a declaration', &
            '  inspect NAME     Show a declaration and its documentation', &
            '  explain POS      Explain an expression at FILE:LINE:COLUMN', &
            '  rename NAME NEW  Plan a project-wide symbol rename', &
            '  calls NAME   Show procedures called by NAME', &
            '  callers NAME Show procedures calling NAME', &
            '  hierarchy NAME  Show both callers and callees', &
            '  uses NAME    Locate resolved procedure and type references', &
            '  extends NAME Show types derived from NAME', &
            '  macros       List CPP names tested, defined or undefined', &
            '  dependencies Show Fortran compilation prerequisites', &
            '  coupling     Rank modules by direct consumers and show dependency counts', &
            '  complexity   Rank procedures by cyclomatic complexity', &
            '  cfg NAME     Show the control-flow graph of one procedure', &
            '  symbols      List declared names, types and scopes', &
            '  imports      Inspect USE associations and host imports', &
            '  procedures   List procedure signatures and interfaces', &
            '  outline      Show the structure of each file as a tree', &
            '  index        Summarize a source tree', '', &
            'Maintain source', &
            '  format       Check formatting and apply fixes', &
            '  docs         Generate and check documentation', '', &
            'Inspect source', &
            '  effects      Show statement effects and analysis gaps', &
            '  tag          Annotate statements with their classification', &
            '  lexemes      Display lexical tokens and source ranges', '', &
            "Run 'flint COMMAND --help' for details."
    case ('symbols','imports','effects','procedures')
        write(out,'(a)') 'Usage: flint '//trim(command)//' [OPTIONS] [PATH...]', ''
        select case(command)
        case ('symbols')
            write(out,'(a)') 'List named scopes and explicit declarations with their types, attributes and known ranks.'
        case ('imports')
            write(out,'(a)') 'List USE and IMPORT statements, including renames and resolution of explicit names.'
        case ('procedures')
            write(out,'(a)') 'Show procedure headers, argument lists, results, interface bodies and source locations.'
        case ('effects')
            write(out,'(a)') 'Show possible operations by statement. Gaps identify incomplete analysis.', &
                'Use --json to include generic statement gaps on non-executable lines.', &
                'Event order does not imply evaluation order or reachability.'
        end select
        write(out,'(a)') '', 'Examples:', '  flint '//trim(command)//' tests/corpus/stations', &
            '  flint '//trim(command)//' --json --cpp --openmp src/', '', &
            'Options:', '  --json       Write one JSON object per record'
        if (command=='imports') write(out,'(a)') &
            '  --unused     Show unreferenced ONLY names for review; skip public re-exports.'
        if (command=='procedures') write(out,'(a)') &
            '  --unused     Review public module procedures with no known consumers in these sources.', &
            '  --unused-arguments  Show dummy arguments with no apparent references in the procedure.'
    case ('cfg')
        write(out,'(a)') 'Usage: flint cfg NAME [OPTIONS] [PATH...]', '', &
            '       flint cfg --unreachable [OPTIONS] [PATH...]', '', &
            'Show basic blocks and transfers for one procedure or main program.', &
            'Qualify ambiguous names with module::procedure. Use <main> for an unnamed main.', '', &
            'Examples:', '  flint cfg report tests/corpus/stations', &
            '  flint cfg syntax::classify --dominators -I build src/', &
            '  flint cfg syntax::classify --loops -I build src/', &
            '  flint cfg syntax::classify --dot -I build src/ | dot -Tsvg -o classify.svg', '', &
            '  flint cfg --unreachable --openmp -I build src/', '', &
            '  --dominators   Show immediate dominators and post-dominators of each block', &
            '  --loops        Show natural loop headers, nesting, back edges and exits', &
            '  --reaching     Show possible sources of scalar reads (text or JSON)', &
            '  --data-deps    Graph scalar and loop array dependencies (text, DOT or JSON)', &
            '  --loop-deps    Report loop-carried dependencies and uncertainty (text or JSON)', &
            '  --vectorize    Review loops for SIMD opportunities and obstacles (advice only; text or JSON)', &
            '    --candidates List all compiler checks and candidates with warnings', &
            '    --obstacles  List all dependencies, access concerns and unresolved loops', &
            '    --detailed   Show the full evidence for each selected loop (text only)', &
            '    --strict-ieee  Flag possible IEEE effects in the overview and review priorities', &
            '  --unreachable  Report unreachable code in NAME or all procedures (only with text or JSON)', &
            '  --dot          Emit Graphviz DOT', '  --json         Emit a graph or an array of findings'
    case ('complexity')
        write(out,'(a)') 'Usage: flint complexity [OPTIONS] [PATH...]', '', &
            'Rank procedures and main programs by cyclomatic complexity.', &
            'Scores start at one and increase with decisions. Also show maximum', &
            'control nesting, body statement count and source location.', '', &
            'Examples:', '  flint complexity src/', '  flint complexity --json --openmp -I build src/', '', &
            '  --json       Emit a ranked JSON array'
    case ('coupling')
        write(out,'(a)') 'Usage: flint coupling [OPTIONS] [PATH...]', '', &
            'Rank modules by direct consumers (fan-in). Fan-out counts direct dependencies.', &
            'Totals include indirect relationships, counting each reachable unit once.', &
            'Unresolved USE modules produce warnings and are excluded from counts.', '', &
            'Examples:', '  flint coupling tests/corpus/stations', &
            '  flint coupling --json --openmp -I build src/', '', &
            'Options:', '  --json           Emit a JSON array including direct consumers and dependencies', &
            '  --external NAME  Acknowledge an external provider without a warning (repeatable)', &
            '  --strict         Fail on unresolved modules unless declared external'
    case ('dependencies')
        write(out,'(a)') 'Usage: flint dependencies [OPTIONS] [PATH...]', '', &
            'List direct source dependencies and included headers for each file.', &
            'Select the providers of all non-intrinsic modules or mark them external.', '', &
            'Examples:', &
            '  flint dependencies tests/corpus/stations', &
            '  flint dependencies --make --build-dir build --openmp src/', &
            '  flint dependencies --dot --external mpi src/', '', &
            'Options:', &
            '  --json           Emit a JSON array of file records', &
            '  --dot            Emit Graphviz DOT (dashed edges for includes)', &
            '  --make           Emit GNU Make prerequisites for flat object names', &
            '  --build-dir DIR  Search DIR and use $(OUT)/ for objects and headers there (--make)', &
            '  --external NAME  Allow an externally supplied module (repeatable)'
    case ('find')
        call find_help(out)
    case ('explain')
        write(out,'(a)') 'Usage: flint explain FILE:LINE:COLUMN [OPTIONS] [PATH...]', '', &
            'Select an expression token by one-based line and byte column.', &
            'Include the queried file and providers in the selected paths.', &
            'Shows inferred types, kinds, ranks, shapes and supporting declarations.', '', &
            '  --whole         Explain the enclosing expression region', &
            '  --json          Write one JSON object with the operand tree', &
            '  --processor standard|gfortran    Interpret kind numbers', &
            '  --processor-file FILE           Load a processor profile', &
            '  --default-integer-8, --default-real-8, --default-double-8'
    case ('rename')
        write(out,'(a)') 'Usage: flint rename NAME NEW [OPTIONS] [PATH...]', '', &
            'Select a declared variable, parameter or procedure by name or FILE:LINE:COLUMN.', &
            'Include all clients. Free-form source without preprocessing or includes only.', &
            'Reports proposed edits by default. Explicit USE aliases keep their local spelling.', '', &
            '  --diff       Preview a unified patch', &
            '  --write      Apply verified edits'
    case ('definition','references','inspect')
        write(out,'(a)') 'Usage: flint '//trim(command)//' NAME [OPTIONS] [PATH...]', '', &
            'Resolve a declared name or a qualified name such as model::step::dt.', &
            'Use FILE:LINE:COLUMN to follow a reference (one-based byte columns).', &
            'Include defining modules and their clients in the selected project.', '', &
            '  --json       Write one JSON object per result', &
            'Status: 0 = found, 1 = missing, 2 = ambiguous name or error.'
    case ('calls','callers','hierarchy','extends','uses')
        write(out,'(a)') 'Usage: flint '//trim(command)//' NAME [OPTIONS] [PATH...]', ''
        select case(command)
        case ('calls')
            write(out,'(a)') 'Follow resolved calls from a procedure or program. Unresolved CALL', &
                'statements, including component calls, are leaves at the call site.'
        case ('callers')
            write(out,'(a)') 'Follow resolved calls back to the procedures or programs making them.'
        case ('hierarchy')
            write(out,'(a)') 'Show both callers and calls, with independent depth and cycle tracking.'
        case ('extends')
            write(out,'(a)') 'Show derived types that extend NAME, following resolved parent types.'
        case ('uses')
            write(out,'(a)') 'Show resolved imports, calls, type declarations, constructors and', &
                'extensions of a procedure or derived type. For spelling matches use find.'
        end select
        write(out,'(a)') '', 'Include both definitions and clients. Qualify ambiguous names with MODULE::NAME.', &
            'Examples:', '  flint '//trim(command)//' '//trim(merge('Grid','step',command=='extends'))//' src/', &
            '', 'Options:', '  --json       Emit one JSON object per result'
        if (command/='uses') write(out,'(a)') '  --depth N    Follow N levels (default 1)', &
            '  --ascii      Draw branches with ASCII characters'
        write(out,'(a)') '', 'Exit status: 0 = definition found, 1 = no definition, 2 = ambiguous name or error.'
    case ('macros')
        write(out,'(a)') 'Usage: flint macros [NAME] [OPTIONS] [PATH...]', '', &
            'Count CPP names in conditions, definitions and undefinitions, or list', &
            'directives mentioning one case-sensitive name. Reads all branches of', &
            'selected files without following includes or evaluating conditions.', &
            '"Before set" counts tests before any top-level #define or #undef of', &
            'that name in the same file. These are potential build switches.', '', &
            'Examples:', '  flint macros src/', '  flint macros DEBUG src/', '', &
            'Options:', '  --exclude PATH  Skip a file or directory (repeatable)', &
            '  --json          Emit one JSON object per name or occurrence', '', &
            'PATH defaults to the current directory. Use ./DIR to force a path.'
    case ('docs')
        write(out,'(a)') 'Usage: flint docs COMMAND [OPTIONS] [PATH...]', '', &
            '  generate     Write reStructuredText reference pages', &
            '  check        Report missing documentation', '', &
            'Examples:', &
            '  flint docs generate src/ -o reference/', &
            '  flint docs check --arguments src/', '', &
            "Run 'flint docs COMMAND --help' for details."
    case ('docs generate')
        write(out,'(a)') 'Usage: flint docs generate -o DIR [OPTIONS] [PATH...]', '', &
            'Write a reStructuredText page for each module. Existing pages with', &
            'the same names are replaced. Graphs are exported for external rendering.', '', &
            'Examples:', &
            '  flint docs generate src/ -o reference/', &
            '  flint docs generate src/ -o api/ --markup doxygen --call-graphs dot', '', &
            'Options:', &
            '  -o, --output DIR        Output directory (required)', &
            '  --markup MODE           Read comments as plain (default), rst or doxygen', &
            '  --index FILE.rst        Add a module listing in the output directory', &
            '  --index-title TITLE     Set the listing title (default: API reference)', &
            '  --link-format html      Link to HTML pages and anchors', &
            '  --module-links          Link modules to providers and consumers', &
            '  --source-url TEMPLATE   Link to source using {path} and optional {line}', &
            '  --call-graphs FORMAT    Export caller and callee graphs as dot or d2', &
            '  --graph-depth N         Follow N calls in each direction (default: 1)', &
            '  --include-private       Generate graphs for private procedures too', &
            '  --reports DIR           Write parse, exclusion and reference reports', &
            '  -j, --jobs N            Use up to N workers'
    case ('docs check')
        write(out,'(a)') 'Usage: flint docs check [OPTIONS] [PATH...]', '', &
            'Report missing descriptions for types, components, generic interfaces', &
            'and module data. Each finding includes the source file and line.', '', &
            'Examples:', &
            '  flint docs check src/', &
            '  flint docs check --strict --arguments -I include src/', '', &
            'Options:', &
            '  --arguments            Also check dummy arguments', &
            '  --strict               Check unit headers, abstract types, private', &
            '                         parameters, bindings and deferred headers', &
            '  --defer-include FILE   Skip findings from this header unless strict', '', &
            'Exit status: 0 = complete, 1 = missing documentation, 2 = error.'
    case ('format')
        write(out,'(a)') 'Usage: flint format [OPTIONS] PATH...', '', &
            'Report findings by default. Preview fixes with --diff or apply them', &
            'with --write. Use --explain RULE for fix availability and settings.', '', &
            'Examples:', &
            '  flint format --diff src/', &
            '  flint format --only operator-spacing --write step.F90', &
            '  flint format --explain indentation', '', &
            'Rules:', &
            '  --list-rules            List available rules', &
            '  --explain RULE          Show examples, exceptions and settings', &
            '  --only LIST             Select comma-separated rules (repeatable)', &
            '  --skip LIST             Skip rules, overriding --only (repeatable)', &
            '  --config FILE           Use FILE instead of the nearest flint.toml', '', &
            'Options:', &
            '  --diff                  Preview selected fixes as a unified diff', &
            '  --write                 Apply selected fixes in place', &
            '  --[no-]strict           Require exact spacing and stricter continuations', &
            '  --[no-]do-controls      Compact DO loop controls', &
            '  --exclude-function NAME Skip comma spacing for this callable', '', &
            'Exit status: 0 = clean or fixed, 1 = findings remain, 2 = error.'
    case ('index')
        write(out,'(a)') 'Usage: flint index [OPTIONS] [PATH...]', '', &
            'Summarize source size, statements and program units. With --cpp,', &
            'statements and structure reflect active branches. Line counts and', &
            'size always cover complete files.', '', &
            'Examples:', &
            '  flint index src/', &
            '  flint index --extended src/', &
            '  flint index --json -DDEBUG -I include src/', '', &
            'Options:', &
            '  --extended   Count types, interfaces, line categories and declarations', &
            '  --json       Emit one JSON object including zero counts and exact bytes'
    case ('outline')
        write(out,'(a)') 'Usage: flint outline [OPTIONS] [PATH...]', '', &
            'Show a tree per file with source line numbers. Modules, programs,', &
            'procedures, derived types and interfaces appear in source order.', '', &
            'Examples:', &
            '  flint outline src/', &
            '  flint outline --cpp src/step.F90', &
            '  flint outline --flat src/', '', &
            'Options:', &
            '  --ascii   Draw the tree with ASCII instead of Unicode', &
            '  --flat    List program unit headers as path:line:column: header', &
            '            (omits derived types and interface headings)'
    case ('tag')
        write(out,'(a)') 'Usage: flint tag [OPTIONS] [PATH...]', '', &
            'Label each Fortran statement. Continuation lines have a blank label.', '', &
            'Common tags:', &
            '  M module       S subroutine   F function      T derived type', &
            '  U use          D declaration  C construct     E executable', '', &
            'Examples:', &
            '  flint tag step.F90', &
            '  flint tag --expressions step.F90', &
            '  flint tag --tree -L 40:45 --cpp step.F90', &
            '  flint tag --json -I include src/', '', &
            '  -L, --lines N[:M]  Select statements touching lines N through M (inclusive).', &
            '  --list-features  List known feature names and their history without reading files.', &
            '  --features     List tracked feature uses, their history and policy status.', &
            '  --std EDITION  Report disallowed features (f66, f77, f90, f95, f2003, f2008, f2018, f2023).', &
            '  --enable-feature NAME   Allow a feature regardless of edition.', &
            '  --disable-feature NAME  Disallow a feature regardless of edition.', &
            '  --strict       Exit 1 if the feature report finds a disallowed use.', &
            '  --expanded     Show semantic tokens with origins, including all resolved includes.', &
            '  --grammar      JSON with grammar parts, scope boundaries and array specifications.', &
            '  --expressions  List top-level expression roles and semantic tokens.', &
            '                 With --json add regions and coverage to each statement.', &
            '  --tree         Show source statements and expression trees (experimental).', &
            '                 Implies --expressions. Unsupported regions keep their tokens.', &
            '  --types        Annotate --tree with inferred types, kinds and ranks.', &
            '  --kind-values  Include resolved kind numbers in typed JSON.', &
            '  --assignments  Report assignment checks as JSON lines.', &
            '  --processor NAME  Kind assumptions: gfortran (default) or standard.', &
            '  --processor-file FILE  Load target kinds from a processor probe.', &
            '  -fdefault-integer-8, -fdefault-real-8, -fdefault-double-8  Override defaults.', &
            '  --access       Show assignment targets and name accesses with --types.', &
            '                 Directories and multiple files resolve imported objects.', &
            '  --dependencies Show direct assignment dependencies and statement accesses.', &
            '  --unresolved   List uncertain accesses and incomplete coverage only.', &
            '  --compact      Print one line per expression with --tree.', &
            '  --ascii        Draw --tree branches with ASCII characters.', &
            '  --json         Emit one JSON object per statement with scope, declaration', &
            '                 details and zero-based byte ranges (end excluded).'
    case ('lexemes')
        write(out,'(a)') 'Usage: flint lexemes [OPTIONS] [PATH...]', '', &
            'Show how the scanner divides a file into tokens, whitespace, comments,', &
            'directives and other source fragments. Each line gives the file, start', &
            'byte, end byte and kind. Offsets start at zero; the end is excluded.', '', &
            'Examples:', &
            '  flint lexemes step.F90', &
            '  flint lexemes --cpp step.F90', '', &
            'With preprocessing enabled, inactive fragments are marked and retained.'
    end select
    if (command/=''.and.command/='macros') write(out,'(a)') '', &
        '  --openmp        Activate OpenMP conditional source lines (not directives).', &
        '  --fixed-form    Use fixed form (default for .f, .for, .ftn, .f77).', &
        '  --fixed-line-length N   Last significant column (default 72; 0 for unlimited).', &
        '  --free-form     Use free form (default for other files).'
    select case(command)
    case ('','docs','find','macros')
        ! These pages already contain all their options.
    case default
        write(out,'(a)') '', 'Source selection:'
        select case(command)
        case ('tag')
            write(out,'(a)') '  --dependency PATH  Link Fortran sources without tagging them (repeatable; implies --types)'
        case ('calls','callers','hierarchy','uses','extends','definition','references','inspect','explain')
            write(out,'(a)') '  --dependency PATH  Follow references into additional Fortran sources (repeatable)'
        case ('symbols','imports','effects','procedures')
            write(out,'(a)') '  --dependency PATH  Link additional sources without reporting them (repeatable)'
        end select
        if (command/='format') write(out,'(a)') '  PATH defaults to the current directory.'
        if (command=='complexity'.or.command=='cfg') then
            write(out,'(a)') '  Analysis uses active preprocessor branches.'
        else if (command=='dependencies'.or.command=='coupling') then
            write(out,'(a)') '  Dependency analysis uses active preprocessor branches.'
        else if (command=='docs generate'.or.command=='docs check') then
            write(out,'(a)') '  Documentation uses active preprocessor branches.'
        else
            write(out,'(a)') '  --cpp              Select active branches (default: all branches)'
            if (command=='format') write(out,'(a)') '                     Physical line checks still cover all branches.'
        end if
        write(out,'(a)') '  --exclude PATH     Skip a file or directory (repeatable)', &
            '  --cpp-mode MODE    Enable CPP with default, traditional or paste source expansion.', &
            '  -DNAME[=VALUE]     Define a macro and enable preprocessing', &
            '  -UNAME             Undefine a macro and enable preprocessing', &
            '  -I, --include DIR  Search DIR for headers and enable preprocessing', &
            '  --strict-includes  Disable fallback search in selected directory trees', &
            '  --no-standard      Allow Q exponents (--standard is the default)'
    end select
    if (present(unit)) stop
    call exit_status(2)
end subroutine
