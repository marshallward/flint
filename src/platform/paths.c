/* Linux/BSD directory traversal. Only follow symlinks explicitly named
 * on the command line. FTS paths are borrowed until the next fts_read. */
#define _XOPEN_SOURCE 700
#include <errno.h>
#include <fts.h>
#include <stdio.h>
#include <string.h>
#include <sys/stat.h>
#include <stdlib.h>
#include <limits.h>
#include <unistd.h>

/* A dependency may not be checked out yet. Resolve an alias and its
 * existing ancestors so the exclusion still applies to the missing file. */
static int resolve_missing(const char *path, char *result, int depth)
{
    if (depth > 40) return -1;
    if (realpath(path, result)) return 0;
    if (errno != ENOENT || strlen(path) >= PATH_MAX) return -1;
    char copy[PATH_MAX], link[PATH_MAX], parent[PATH_MAX];
    strcpy(copy, path);
    char *base = strrchr(copy, '/');
    if (base) *base++ = '\0';
    else base = copy;
    const char *dir = base == copy ? "." : (*copy ? copy : "/");
    ssize_t n = readlink(path, link, sizeof link);
    if (n > 0 && n < PATH_MAX) {
        link[n] = '\0';
        if (*link == '/') return resolve_missing(link, result, depth+1);
        if (snprintf(parent, sizeof parent, "%s/%s", dir, link) >= PATH_MAX) return -1;
        return resolve_missing(parent, result, depth+1);
    }
    if (resolve_missing(dir, parent, depth+1)) return -1;
    return snprintf(result, PATH_MAX, "%s%s%s", parent, !strcmp(parent, "/") ? "" : "/", base) >= PATH_MAX ? -1 : 0;
}

int canonical_path(const char *path, char *result, size_t capacity, int missing)
{
    char full[PATH_MAX];
    if (missing) {
        if (resolve_missing(path, full, 0)) return -1;
    } else if (!realpath(path, full)) return -1;
    size_t length = strlen(full);
    if (length > capacity) return -1;
    memcpy(result, full, length);
    return (int)length;
}

int ensure_directory(const char *path)
{
    char *copy = strdup(path);
    if (!copy) return 1;
    for (char *p = copy + 1; ; ++p) {
        if (*p && *p != '/') continue;
        char saved = *p;
        *p = 0;
        struct stat st;
        if ((mkdir(copy, 0777) && errno != EEXIST) ||
            stat(copy, &st) || !S_ISDIR(st.st_mode)) {
            fprintf(stderr, "Cannot create directory: %s\n", copy);
            free(copy);
            return 1;
        }
        if (!saved) break;
        *p = saved;
    }
    free(copy);
    return 0;
}

extern void accept_path(const char *path, size_t length, int explicit_file);

static int by_name(const FTSENT **a, const FTSENT **b)
{
    return strcmp((*a)->fts_name, (*b)->fts_name);
}

int walk_path(char *root, int docs)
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
        case FTS_SL:
        case FTS_SLNONE:
            if (docs) accept_path(entry->fts_path, entry->fts_pathlen, 2);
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
