/* Linux/BSD directory traversal. Only follow symlinks explicitly named
 * on the command line. FTS paths are borrowed until the next fts_read. */
#include <errno.h>
#include <fts.h>
#include <stdio.h>
#include <string.h>

extern void accept_path(const char *path, size_t length, int explicit_file);

static int by_name(const FTSENT **a, const FTSENT **b)
{
    return strcmp((*a)->fts_name, (*b)->fts_name);
}

int walk_path(char *root)
{
    char *roots[] = {root, NULL};
    FTS *tree = fts_open(roots, FTS_PHYSICAL | FTS_COMFOLLOW | FTS_NOCHDIR, by_name);
    if (!tree) {
        perror(root);
        return 1;
    }
    int failed = 0;
    FTSENT *entry;
    while ((entry = fts_read(tree))) {
        if (entry->fts_level && entry->fts_name[0] == '.') {
            if (entry->fts_info == FTS_D)
                fts_set(tree, entry, FTS_SKIP);
            continue;
        }
        switch (entry->fts_info) {
        case FTS_F:
            accept_path(entry->fts_path, entry->fts_pathlen, entry->fts_level == 0);
            break;
        case FTS_DNR:
        case FTS_ERR:
        case FTS_NS:
            fprintf(stderr, "%s: %s\n", entry->fts_path, strerror(entry->fts_errno));
            failed = 1;
            break;
        case FTS_D:
        case FTS_DP:
            break;
        default:
            if (!entry->fts_level) {
                fprintf(stderr, "%s: expected a regular file or directory\n", root);
                failed = 1;
            }
        }
    }
    if (errno) {
        perror(root);
        failed = 1;
    }
    if (fts_close(tree)) {
        perror(root);
        failed = 1;
    }
    return failed;
}
