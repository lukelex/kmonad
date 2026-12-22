// kind: 0 relative movement, 1 wheel (positive right/up), 2 button
// (0 left, 1 right, 2 middle; value 1 down, 0 up).
#ifdef __linux__
#include <linux/uinput.h>
#include <fcntl.h>
#include <unistd.h>
#include <sys/ioctl.h>

int km_pointer_open(void) {
    int fd = open("/dev/uinput", O_WRONLY | O_CLOEXEC);
    if (fd < 0) return -1;
    struct uinput_setup setup = {
        .id = { BUS_USB, 0x1235, 0x567a, 1 },
        .name = "KMonad simulated mouse"
    };
    if (ioctl(fd, UI_SET_EVBIT, EV_REL) < 0 ||
        ioctl(fd, UI_SET_RELBIT, REL_X) < 0 ||
        ioctl(fd, UI_SET_RELBIT, REL_Y) < 0 ||
        ioctl(fd, UI_SET_RELBIT, REL_WHEEL) < 0 ||
        ioctl(fd, UI_SET_RELBIT, REL_HWHEEL) < 0 ||
        ioctl(fd, UI_SET_EVBIT, EV_KEY) < 0 ||
        ioctl(fd, UI_SET_KEYBIT, BTN_LEFT) < 0 ||
        ioctl(fd, UI_SET_KEYBIT, BTN_RIGHT) < 0 ||
        ioctl(fd, UI_SET_KEYBIT, BTN_MIDDLE) < 0 ||
        ioctl(fd, UI_DEV_SETUP, &setup) < 0 ||
        ioctl(fd, UI_DEV_CREATE) < 0) {
        close(fd);
        return -1;
    }
    return fd;
}

void km_pointer_close(int fd) {
    ioctl(fd, UI_DEV_DESTROY);
    close(fd);
}

int km_pointer_send(int fd, int kind, int x, int y) {
    struct input_event frame[3] = {0};
    int n = 0;
    if (kind == 2) {
        frame[n++] = (struct input_event){.type=EV_KEY, .code=BTN_LEFT+x, .value=y};
    } else {
        if (x) frame[n++] = (struct input_event){.type=EV_REL, .code=kind ? REL_HWHEEL : REL_X, .value=x};
        if (y) frame[n++] = (struct input_event){.type=EV_REL, .code=kind ? REL_WHEEL : REL_Y, .value=y};
    }
    // The final zeroed event is SYN_REPORT.
    size_t bytes = (n+1) * sizeof(*frame);
    return write(fd, frame, bytes) == (ssize_t)bytes ? 0 : -1;
}
#elif defined(_WIN32)
#include <windows.h>
int km_pointer_open(void) { return 0; }
void km_pointer_close(int fd) { (void)fd; }
int km_pointer_send(int fd, int kind, int x, int y) {
    (void)fd;
    INPUT ev[2] = {0};
    UINT n = 1;
    if (kind == 0) {
        ev[0].mi.dwFlags = MOUSEEVENTF_MOVE;
        ev[0].mi.dx = x;
        ev[0].mi.dy = y;
    } else if (kind == 1) {
        n = 0;
        if (x) {
            ev[n].mi.dwFlags = MOUSEEVENTF_HWHEEL;
            ev[n++].mi.mouseData = x * WHEEL_DELTA;
        }
        if (y) {
            ev[n].mi.dwFlags = MOUSEEVENTF_WHEEL;
            ev[n++].mi.mouseData = y * WHEEL_DELTA;
        }
    } else {
        const DWORD down[] = {MOUSEEVENTF_LEFTDOWN,MOUSEEVENTF_RIGHTDOWN,MOUSEEVENTF_MIDDLEDOWN};
        const DWORD up[] = {MOUSEEVENTF_LEFTUP,MOUSEEVENTF_RIGHTUP,MOUSEEVENTF_MIDDLEUP};
        ev[0].mi.dwFlags = y ? down[x] : up[x];
    }
    return SendInput(n, ev, sizeof(INPUT)) == n ? 0 : -1;
}
#elif defined(__APPLE__)
#include <ApplicationServices/ApplicationServices.h>
int km_pointer_open(void) { return 0; }
void km_pointer_close(int fd) { (void)fd; }
int km_pointer_send(int fd, int kind, int x, int y) {
    (void)fd;
    CGEventRef event;
    if (kind == 1) {
        event = CGEventCreateScrollWheelEvent(NULL, kCGScrollEventUnitLine, 2, y, -x);
    } else {
        CGEventRef current = CGEventCreate(NULL);
        if (!current) return -1;
        CGPoint p = CGEventGetLocation(current);
        CFRelease(current);
        CGEventType type = kCGEventMouseMoved;
        CGMouseButton button = kCGMouseButtonLeft;
        if (kind == 0) {
            p.x += x;
            p.y += y;
            const CGEventType drag[] = {kCGEventLeftMouseDragged,kCGEventRightMouseDragged,kCGEventOtherMouseDragged};
            for (int i=0; i<3; ++i) {
                if (CGEventSourceButtonState(kCGEventSourceStateCombinedSessionState,i)) {
                    button = i;
                    type = drag[i];
                    break;
                }
            }
        } else {
            const CGEventType down[] = {kCGEventLeftMouseDown,kCGEventRightMouseDown,kCGEventOtherMouseDown};
            const CGEventType up[] = {kCGEventLeftMouseUp,kCGEventRightMouseUp,kCGEventOtherMouseUp};
            button = x;
            type = y ? down[x] : up[x];
        }
        event = CGEventCreateMouseEvent(NULL,type,p,button);
    }
    if (!event) return -1;
    CGEventPost(kCGHIDEventTap,event);
    CFRelease(event);
    return 0;
}
#endif
