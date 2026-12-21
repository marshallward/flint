/* Commit a completed edit in the source directory, never truncate the input. */
#define _POSIX_C_SOURCE 200809L
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

int replace_source(const char *path, const char *original, size_t old_size,
                   const char *edited, size_t size)
{
    struct stat st, now;
    int result = -1, fd = -1, created = 0;
    char *tmp = NULL;
    int src = open(path, O_RDWR | O_NOFOLLOW);
    if (src < 0 || fstat(src, &st)) goto done;
    if (!S_ISREG(st.st_mode) || st.st_nlink != 1 || st.st_uid != geteuid()) {
        fprintf(stderr, "%s: expected a single-link regular file owned by you\n", path);
        result = 1;
        goto done;
    }
    if (st.st_size != (off_t)old_size) goto stale;
    for (size_t pos = 0; pos < old_size;) {
        char buf[16384];
        ssize_t n = read(src, buf, sizeof buf);
        if (n < 0) goto done;
        if (!n || (size_t)n > old_size - pos || memcmp(buf, original + pos, n)) goto stale;
        pos += n;
    }
    tmp = malloc(strlen(path) + sizeof ".flint.XXXXXX");
    if (!tmp) goto done;
    sprintf(tmp, "%s.flint.XXXXXX", path);
    fd = mkstemp(tmp);
    if (fd < 0) goto done;
    created = 1;
    for (size_t pos = 0; pos < size;) {
        ssize_t n = write(fd, edited + pos, size - pos);
        if (n <= 0) goto done;
        pos += n;
    }
    if (fchmod(fd, st.st_mode & 0777)) goto done;
    int status = close(fd);
    fd = -1;
    if (status || lstat(path, &now)) goto done;
    if (now.st_ino != st.st_ino || now.st_dev != st.st_dev ||
        now.st_ctim.tv_sec != st.st_ctim.tv_sec || now.st_ctim.tv_nsec != st.st_ctim.tv_nsec)
        goto stale;
    if (rename(tmp, path)) goto done;
    result = 0;
    goto done;
stale:
    fprintf(stderr, "%s: source changed during formatting\n", path);
    result = 1;
done:
    if (result < 0) perror(path);
    if (fd >= 0) close(fd);
    if (created && result) unlink(tmp);
    free(tmp);
    if (src >= 0) close(src);
    return result;
}
