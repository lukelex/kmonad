// Foreground-only two-keyboard experiment. No KMonad hook, no persisted IDs.
#include <windows.h>
#include <interception.h>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include "trial.hpp"

static trial::Trial run;
static int slot;
static int selected(int id) { return id == slot; }

struct Filter {
    InterceptionContext context = nullptr;
    bool held = false;

    bool start() {
        context = interception_create_context();
        if (!context) return false;
        wchar_t hardware[1024]{};
        if (!interception_get_hardware_id(context, slot, hardware, sizeof hardware))
            return false;
        interception_set_filter(context, selected, INTERCEPTION_FILTER_KEY_ALL);
        return interception_get_filter(context, slot) == INTERCEPTION_FILTER_KEY_ALL;
    }

    bool pump() {
        if (!context) return true;
        InterceptionDevice id = interception_wait_with_timeout(context, 1);
        if (!id) return true;
        InterceptionStroke packet{};
        if (id != slot || interception_receive(context, id, &packet, 1) != 1) return false;
        InterceptionKeyStroke key{};
        std::memcpy(&key, packet, sizeof key);
        // Only the fixed A test position may be changed. Forward any other
        // packet unchanged, then abort the trial.
        bool expected = key.code == trial::a && !(key.state & ~INTERCEPTION_KEY_UP);
        if (expected) {
            run.remap((key.state & INTERCEPTION_KEY_UP) != 0);
            key.code = trial::b;
            std::memcpy(packet, &key, sizeof key);
        }
        if (interception_send(context, id, &packet, 1) != 1) return false;
        if (expected) held = !(key.state & INTERCEPTION_KEY_UP);
        return expected;
    }

    bool stop() {
        if (!context) return true;
        bool released = true;
        if (held) {
            InterceptionKeyStroke release{trial::b, INTERCEPTION_KEY_UP, 0};
            InterceptionStroke packet{};
            std::memcpy(packet, &release, sizeof release);
            released = interception_send(context, slot, &packet, 1) == 1;
            held = false;
        }
        interception_set_filter(context, selected, INTERCEPTION_FILTER_KEY_NONE);
        bool cleared = interception_get_filter(context, slot) == INTERCEPTION_FILTER_KEY_NONE;
        interception_destroy_context(context);
        context = nullptr;
        return released && cleared;
    }
    ~Filter() { stop(); }
};

static const char *instructions[] = {
    "1. Tap A on target keyboard.",
    "2. Tap A on untouched keyboard.",
    "3. Tap A on target (expect B).",
    "4. Tap A on untouched (expect A).",
    "5. Overlap A on both, then release both before repeat.",
    "6. Filter off. Tap A on target again."
};

static bool next_phase;
static LRESULT CALLBACK window_proc(HWND window, UINT message, WPARAM wp, LPARAM lp) {
    switch (message) {
    case WM_PAINT: {
        PAINTSTRUCT paint{};
        HDC dc = BeginPaint(window, &paint);
        RECT bounds{};
        GetClientRect(window, &bounds);
        if (run.phase != trial::complete)
            DrawTextA(dc, instructions[run.phase], -1, &bounds, DT_CENTER | DT_VCENTER | DT_SINGLELINE);
        EndPaint(window, &paint);
        return 0;
    }
    case WM_CLOSE:
    case WM_SYSKEYDOWN:
    case WM_SYSKEYUP:
    case WM_KILLFOCUS:
    case WM_INPUT_DEVICE_CHANGE:
        run.failed = true;
        return 0;
    case WM_LBUTTONUP:
        next_phase = true;
        return 0;
    case WM_INPUT: {
        RAWINPUT data{};
        UINT size = sizeof data;
        if (GetRawInputData(reinterpret_cast<HRAWINPUT>(lp), RID_INPUT, &data, &size,
                            sizeof(RAWINPUTHEADER)) == UINT(-1) ||
            data.header.dwType != RIM_TYPEKEYBOARD || (data.data.keyboard.Flags & (RI_KEY_E0 | RI_KEY_E1)))
            run.failed = true;
        else
            run.physical(reinterpret_cast<trial::Device>(data.header.hDevice),
                         data.data.keyboard.MakeCode, data.data.keyboard.Flags & RI_KEY_BREAK);
        break;
    }
    case WM_KEYDOWN:
    case WM_KEYUP:
        if (LOWORD(lp) != 1 || (lp & (1 << 24))) run.failed = true;
        run.legacy((lp >> 16) & 255, message == WM_KEYUP);
        return 0;
    }
    return DefWindowProcA(window, message, wp, lp);
}

int main(int argc, char **argv) {
    char *end = nullptr;
    long number = argc == 2 ? std::strtol(argv[1], &end, 10) : 0;
    if (number < 1 || number > INTERCEPTION_MAX_KEYBOARD || !end || *end) {
        std::fprintf(stderr, "Usage: probe CURRENT_TEST_KEYBOARD_SLOT (1-10)\n");
        return 2;
    }
    slot = static_cast<int>(number);
    WNDCLASSA wc{};
    wc.lpfnWndProc = window_proc;
    wc.hInstance = GetModuleHandleA(nullptr);
    wc.hCursor = LoadCursor(nullptr, IDC_ARROW);
    wc.hbrBackground = GetSysColorBrush(COLOR_WINDOW);
    wc.lpszClassName = "KMonadTrial";
    if (!RegisterClassA(&wc)) return 2;
    HWND window = CreateWindowA(wc.lpszClassName, "KMonad test: click inside after each step (60s total)",
                                WS_OVERLAPPEDWINDOW, CW_USEDEFAULT, CW_USEDEFAULT, 650, 180,
                                nullptr, nullptr, wc.hInstance, nullptr);
    if (!window) return 2;
    RAWINPUTDEVICE keyboard{1, 6, RIDEV_DEVNOTIFY, window};
    if (!RegisterRawInputDevices(&keyboard, 1, sizeof keyboard)) return 2;
    ShowWindow(window, SW_SHOW);
    Filter filter;
    const auto deadline = GetTickCount64() + 60000;
    while (!run.failed && run.phase != trial::complete && GetTickCount64() < deadline) {
        MSG msg{};
        if (PeekMessageA(&msg, nullptr, 0, 0, PM_REMOVE)) {
            DispatchMessageA(&msg);
            continue;
        }
        if (GetForegroundWindow() != window || !filter.pump()) break;
        if (next_phase) {
            next_phase = false;
            const auto step = run.phase;
            const auto raw = run.raw, application = run.application;
            const bool filtered = run.filtered.released;
            if (!run.advance()) break;
            // Each released pair is exactly one make and one break. Report
            // only validated counts, never handles or arbitrary key data.
            std::printf("step=%d filtered_A=%d raw_A=%d raw_B=%d app_A=%d app_B=%d\n",
                        int(step) + 1, filtered, raw.original.released, raw.replacement.released,
                        application.original.released, application.replacement.released);
            if (run.phase == trial::mapped && !filter.start()) break;
            if (!run.active() && !filter.stop()) break;
            InvalidateRect(window, nullptr, TRUE);
        }
        if (!filter.context) Sleep(1);
    }
    bool passed = filter.stop() && !run.failed && run.phase == trial::complete;
    if (passed) std::puts("PASS: A/B isolation and return to pass-through");
    else std::fprintf(stderr, "FAIL: incomplete or invalid evidence at step %d\n", int(run.phase) + 1);
    return passed ? 0 : 1;
}
