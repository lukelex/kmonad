#include <linux/input.h>
#include <unistd.h>

extern int km_pointer_send(int, int, int, int);

// Exercise the actual uinput writer without registering a host device.
int check_pointer_frames(void) {
    int fd[2];
    if (pipe(fd) < 0) return 1;
    int failed = km_pointer_send(fd[1], 0, -3, 5) ||
                 km_pointer_send(fd[1], 1, 1, -1) ||
                 km_pointer_send(fd[1], 2, 0, 1) ||
                 km_pointer_send(fd[1], 2, 1, 1) ||
                 km_pointer_send(fd[1], 2, 2, 0);
    close(fd[1]);
    const int expected[][3] = {
        {EV_REL, REL_X, -3}, {EV_REL, REL_Y, 5}, {EV_SYN, SYN_REPORT, 0},
        {EV_REL, REL_HWHEEL, 1}, {EV_REL, REL_WHEEL, -1}, {EV_SYN, SYN_REPORT, 0},
        {EV_KEY, BTN_LEFT, 1}, {EV_SYN, SYN_REPORT, 0},
        {EV_KEY, BTN_RIGHT, 1}, {EV_SYN, SYN_REPORT, 0},
        {EV_KEY, BTN_MIDDLE, 0}, {EV_SYN, SYN_REPORT, 0}
    };
    struct input_event e;
    for (size_t i = 0; i < sizeof(expected)/sizeof(*expected); ++i) {
        if (read(fd[0], &e, sizeof(e)) != sizeof(e) ||
            e.type != expected[i][0] || e.code != expected[i][1] ||
            e.value != expected[i][2]) {
            failed = 1;
            break;
        }
    }
    if (read(fd[0], &e, sizeof(e)) != 0) failed = 1;
    close(fd[0]);
    return failed;
}
