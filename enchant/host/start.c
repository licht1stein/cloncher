// Start Enchant before loading graphics libraries. The adapter and the
// worker initialize concurrently, with no resident service or extra process.
#define _GNU_SOURCE
#include <dlfcn.h>
#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/wait.h>
#include <unistd.h>

int main(int argc, char **argv) {
    bool benchmark = false;
    const char *png = NULL;
    int i = 1;
    if (argc > 1 && !strcmp(argv[1], "--benchmark")) { benchmark = true; i++; }
    else if (argc > 2 && !strcmp(argv[1], "--png")) { png = argv[2]; i += 2; }
    if (i >= argc) return 2;
    int in[2], out[2];
    if (pipe2(in, O_CLOEXEC) || pipe2(out, O_CLOEXEC)) return 2;
    // Keep note staging private without spawning mktemp before every open.
    const char *runtime = getenv("XDG_RUNTIME_DIR");
    char *rows;
    if (asprintf(&rows, "%s/cloncher-ec.XXXXXX", runtime && *runtime ? runtime : "/tmp") < 0)
        return 2;
    int fd = mkstemp(rows);
    if (fd < 0) return 2;
    close(fd);
    pid_t pid = fork();
    if (pid < 0) { unlink(rows); return 2; }
    if (!pid) {
        if (setenv("CLONCHER_ROWS", rows, 1)) _exit(2);
        if (dup2(in[0], STDIN_FILENO) < 0 || dup2(out[1], STDOUT_FILENO) < 0) _exit(2);
        execvp(argv[i], argv + i);
        perror(argv[i]);
        _exit(127);
    }
    close(in[0]);
    close(out[1]);
    signal(SIGPIPE, SIG_IGN);
    FILE *to = fdopen(in[1], "w");
    void *lib = dlopen("$ORIGIN/display.so", RTLD_LAZY | RTLD_LOCAL);
    int (*run)(int, FILE *, bool, const char *) = lib ? dlsym(lib, "display_run") : NULL;
    if (!run) fprintf(stderr, "cloncher-ec: %s\n", dlerror());
    int result = to && run ? run(out[0], to, benchmark, png) : 2;
    if (result >= 0) kill(pid, SIGTERM);
    if (to) fclose(to);
    else close(in[1]);
    close(out[0]);
    int status;
    pid_t waited;
    do { waited = waitpid(pid, &status, 0); } while (waited < 0 && errno == EINTR);
    unlink(rows);
    free(rows);
    if (waited < 0) return 2;
    if (result >= 0) return result;
    return WIFEXITED(status) ? WEXITSTATUS(status) : 128 + WTERMSIG(status);
}
