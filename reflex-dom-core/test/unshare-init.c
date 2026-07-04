/* Move the test process into fresh user and network namespaces so that the
 * fixed ports it uses (selenium on 8000, jsaddle on 8001, chromedriver's
 * debugging port on 9222) cannot clash with anything else on the machine.
 *
 * This must happen in a C constructor rather than in the Haskell main:
 * unshare(CLONE_NEWUSER) fails with EINVAL in a multithreaded process, and
 * this test suite is built with -threaded (warp's time-manager needs the
 * system timer manager, which only exists in the threaded RTS). Constructors
 * run at program load, before the RTS spawns any OS threads, so this is the
 * only point in the binary's lifetime where unsharing a user namespace is
 * still possible.
 *
 * Failure to unshare is not fatal: the tests then run in the host network
 * namespace, where they still work as long as the ports above are free.
 */
#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <net/if.h>
#include <sched.h>
#include <stdio.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/socket.h>
#include <unistd.h>

static void write_proc_file(const char *path, const char *content) {
  int fd = open(path, O_WRONLY);
  if (fd < 0) {
    fprintf(stderr, "unshare-init: open %s failed: %s\n", path, strerror(errno));
    return;
  }
  if (write(fd, content, strlen(content)) < 0)
    fprintf(stderr, "unshare-init: write %s failed: %s\n", path, strerror(errno));
  close(fd);
}

/* Equivalent of "ip link set lo up", without needing iproute2 at runtime. */
static void bring_loopback_up(void) {
  int fd = socket(AF_INET, SOCK_DGRAM, 0);
  if (fd < 0) {
    fprintf(stderr, "unshare-init: socket failed: %s\n", strerror(errno));
    return;
  }
  struct ifreq request;
  memset(&request, 0, sizeof request);
  strncpy(request.ifr_name, "lo", IFNAMSIZ - 1);
  if (ioctl(fd, SIOCGIFFLAGS, &request) == 0) {
    request.ifr_flags |= IFF_UP | IFF_RUNNING;
    if (ioctl(fd, SIOCSIFFLAGS, &request) != 0)
      fprintf(stderr, "unshare-init: SIOCSIFFLAGS failed: %s\n", strerror(errno));
  } else {
    fprintf(stderr, "unshare-init: SIOCGIFFLAGS failed: %s\n", strerror(errno));
  }
  close(fd);
}

__attribute__((constructor))
static void unshare_user_and_network_namespaces(void) {
  uid_t uid = geteuid();
  gid_t gid = getegid();
  if (unshare(CLONE_NEWUSER | CLONE_NEWNET) != 0) {
    fprintf(stderr,
      "unshare-init: unshare(CLONE_NEWUSER | CLONE_NEWNET) failed: %s; "
      "tests will run in the host network namespace\n", strerror(errno));
    return;
  }
  char mapping[64];
  /* setgroups must be denied before an unprivileged process may write gid_map. */
  write_proc_file("/proc/self/setgroups", "deny");
  snprintf(mapping, sizeof mapping, "0 %u 1", (unsigned) uid);
  write_proc_file("/proc/self/uid_map", mapping);
  snprintf(mapping, sizeof mapping, "0 %u 1", (unsigned) gid);
  write_proc_file("/proc/self/gid_map", mapping);
  bring_loopback_up();
}
