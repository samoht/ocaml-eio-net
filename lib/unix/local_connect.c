#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/signals.h>
#include <caml/unixsupport.h>
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/file.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/un.h>
#include <unistd.h>

/* The size of a socket address's path, its terminating NUL included. */
CAMLprim value caml_eio_net_sun_path_size(value v_unit)
{
    (void)v_unit;
    struct sockaddr_un sa;
    return Val_int(sizeof(sa.sun_path));
}

/* Take the exclusive lock that owns a listener's claim. The lock belongs to
 * this descriptor, not to the socket's name, and closing it releases the
 * claim. A final symbolic link is never followed and only a regular file can
 * be a lock. OCaml's Unix.openfile exposes neither O_NOFOLLOW nor flock. */
CAMLprim value caml_eio_net_local_lock(value v_path)
{
    CAMLparam1(v_path);
    struct stat st;
    int fd, e;
    if (memchr(String_val(v_path), '\0', caml_string_length(v_path)) != NULL)
        caml_invalid_argument("Eio_net_unix.Local: NUL byte in path");
    fd = open(String_val(v_path),
              O_RDWR | O_CREAT | O_CLOEXEC | O_NOFOLLOW, 0600);
    if (fd < 0)
        caml_uerror("open", v_path);
    if (fstat(fd, &st) < 0)
    {
        e = errno;
        close(fd);
        caml_unix_error(e, "fstat", v_path);
    }
    if (!S_ISREG(st.st_mode))
    {
        close(fd);
        caml_unix_error(EADDRINUSE, "flock", v_path);
    }
    if (flock(fd, LOCK_EX | LOCK_NB) < 0)
    {
        e = errno;
        close(fd);
        if (e == EACCES || e == EAGAIN || e == EWOULDBLOCK)
            e = EADDRINUSE;
        caml_unix_error(e, "flock", v_path);
    }
    CAMLreturn(Val_int(fd));
}

#if defined(__APPLE__)
/* The calling thread's own working directory, which -1 returns to the
 * process's (libsystem_pthread, exported since macOS 10.12 and not declared
 * by the SDK headers). */
extern int pthread_fchdir_np(int fd);
#endif

#if defined(__linux__)
#include <sys/wait.h>
#endif

/* The address of the name [v_name], relative to a directory, for the system
 * call [fn]: refused as ENAMETOOLONG when it does not fit. */
static void name_address(struct sockaddr_un *sa, value v_name, const char *fn)
{
    size_t len = caml_string_length(v_name);
    if (!caml_string_is_c_safe(v_name))
        caml_invalid_argument("Eio_net_unix.Local: NUL byte in path");
    memset(sa, 0, sizeof(*sa));
    sa->sun_family = AF_UNIX;
    if (len >= sizeof(sa->sun_path))
        caml_unix_error(ENAMETOOLONG, (char *)fn, v_name);
    memcpy(sa->sun_path, String_val(v_name), len + 1);
}

#if defined(__APPLE__)
/* [call] on [sock] and the address [sa], relative to the directory open as
 * [dir] made the working directory of this thread alone, as Git changes
 * directory in unix-socket.c. */
static int at_thread_dir(int dir, int sock, const struct sockaddr_un *sa,
                         int (*call)(int, const struct sockaddr *, socklen_t))
{
    int r = pthread_fchdir_np(dir);
    if (r == 0)
    {
        r = call(sock, (const struct sockaddr *)sa, sizeof(*sa));
        int e = errno;
        /* A pool thread left in another directory would resolve every
         * later relative path wrongly: that is no state to go on from. */
        if (pthread_fchdir_np(-1) != 0)
            abort();
        errno = e;
    }
    return r;
}
#endif

/* connect(2) the socket [v_sock] to the socket named [v_name] in the
 * directory open as [v_dir], without changing the working directory of the
 * process: on macOS from that directory made the working directory of this
 * thread alone; connectat(2) on FreeBSD; the name under the short link
 * /proc/self/fd/<dir> on Linux. The name is copied into the address before
 * the runtime lock is released. */
CAMLprim value caml_eio_net_connect_at(value v_dir, value v_sock, value v_name)
{
    CAMLparam3(v_dir, v_sock, v_name);
    struct sockaddr_un sa;
    int dir = Int_val(v_dir), sock = Int_val(v_sock), r;
#if defined(__APPLE__) || defined(__FreeBSD__)
    name_address(&sa, v_name, "connect");
    caml_enter_blocking_section();
#if defined(__APPLE__)
    r = at_thread_dir(dir, sock, &sa, connect);
#else
    r = connectat(dir, sock, (struct sockaddr *)&sa, sizeof(sa));
#endif
    caml_leave_blocking_section();
    if (r < 0)
        caml_uerror("connect", v_name);
#elif defined(__linux__)
    if (!caml_string_is_c_safe(v_name))
        caml_invalid_argument("Eio_net_unix.Local: NUL byte in path");
    memset(&sa, 0, sizeof(sa));
    sa.sun_family = AF_UNIX;
    int n = snprintf(sa.sun_path, sizeof(sa.sun_path), "/proc/self/fd/%d/%s",
                     dir, String_val(v_name));
    if (n < 0 || (size_t)n >= sizeof(sa.sun_path))
        caml_unix_error(ENAMETOOLONG, "connect", v_name);
    caml_enter_blocking_section();
    r = connect(sock, (struct sockaddr *)&sa, sizeof(sa));
    caml_leave_blocking_section();
    if (r < 0)
        caml_uerror("connect", v_name);
#else
    (void)sa;
    (void)dir;
    (void)sock;
    (void)r;
    caml_unix_error(ENOSYS, "connectat", v_name);
#endif
    CAMLreturn(Val_unit);
}

/* bind(2) the socket [v_sock] to the name [v_name] in the directory open as
 * [v_dir], without changing the working directory of the process: on macOS
 * from that directory made the working directory of this thread alone;
 * bindat(2) on FreeBSD. On Linux, which has neither, a child forked for the
 * purpose changes to the directory and binds the socket it shares with this
 * process, a name made in the directory itself rather than through the
 * /proc/self/fd/<dir> link connect(2) follows. The child inherits the umask, calls only async-signal-safe functions, as
 * POSIX requires of the child of a multithreaded process, never returns to
 * OCaml, and exits with the bind's errno, 0 when it bound. */
CAMLprim value caml_eio_net_bind_at(value v_dir, value v_sock, value v_name)
{
    CAMLparam3(v_dir, v_sock, v_name);
    struct sockaddr_un sa;
    int dir = Int_val(v_dir), sock = Int_val(v_sock), r;
    name_address(&sa, v_name, "bind");
#if defined(__APPLE__) || defined(__FreeBSD__)
    caml_enter_blocking_section();
#if defined(__APPLE__)
    r = at_thread_dir(dir, sock, &sa, bind);
#else
    r = bindat(dir, sock, (struct sockaddr *)&sa, sizeof(sa));
#endif
    caml_leave_blocking_section();
    if (r < 0)
        caml_uerror("bind", v_name);
#elif defined(__linux__)
    int status = 0, e = 0;
    pid_t pid;
    caml_enter_blocking_section();
    pid = fork();
    if (pid == 0)
    {
        if (fchdir(dir) < 0)
            _exit(errno);
        if (bind(sock, (struct sockaddr *)&sa, sizeof(sa)) < 0)
            _exit(errno);
        _exit(0);
    }
    if (pid < 0)
        e = errno;
    else
        while ((r = waitpid(pid, &status, 0)) < 0 && errno == EINTR)
            ;
    if (pid > 0 && r < 0)
        e = errno;
    caml_leave_blocking_section();
    if (pid < 0)
        caml_unix_error(e, "fork", Nothing);
    if (e != 0)
        caml_unix_error(e, "waitpid", Nothing);
    /* A child a signal ended did not say whether it bound. */
    if (!WIFEXITED(status))
        caml_unix_error(EINTR, "bind", v_name);
    if (WEXITSTATUS(status) != 0)
        caml_unix_error(WEXITSTATUS(status), "bind", v_name);
#else
    (void)dir;
    (void)sock;
    (void)r;
    caml_unix_error(ENOSYS, "bindat", v_name);
#endif
    CAMLreturn(Val_unit);
}
