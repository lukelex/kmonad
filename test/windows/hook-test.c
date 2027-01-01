// Exercise the native thread, wait, cancellation and failure paths with
// synthetic messages. Never hook the CI desktop or send keys to applications.
#include <windows.h>
#include <assert.h>
#include <stdbool.h>

static DWORD owner;
static bool deny_open, deny_send;
static unsigned unhooks, forwarded, sent;
static KEYBDINPUT output[16];

static HHOOK WINAPI install(int kind, HOOKPROC callback, HINSTANCE module, DWORD thread) {
    assert(kind == WH_KEYBOARD_LL && callback && !module && !thread);
    owner = GetCurrentThreadId();
    if (deny_open) {
        SetLastError(ERROR_ACCESS_DENIED);
        return NULL;
    }
    return (HHOOK)(UINT_PTR)1;
}

static BOOL WINAPI remove_hook(HHOOK hook) {
    assert(hook && owner == GetCurrentThreadId());
    ++unhooks;
    return TRUE;
}

static LRESULT WINAPI forward(HHOOK hook, int code, WPARAM message, LPARAM data) {
    (void)hook; (void)code; (void)message; (void)data;
    ++forwarded;
    return 0;
}

static UINT WINAPI send_input(UINT n, LPINPUT input, int size) {
    assert(n == 1 && size == sizeof(INPUT) && input->type == INPUT_KEYBOARD);
    if (deny_send) return 0;
    assert(sent < 16);
    output[sent++] = input->ki;
    return 1;
}

#define SetWindowsHookExW install
#define UnhookWindowsHookEx remove_hook
#define CallNextHookEx forward
#define SendInput send_input
#include "../../c_src/keyio_win.c"

static LRESULT key(WPARAM message, DWORD vk, DWORD flags) {
    KBDLLHOOKSTRUCT k = {0};
    k.vkCode = vk;
    k.flags = flags;
    return keyHandler(HC_ACTION, message, (LPARAM)&k);
}

static DWORD WINAPI read_until_closed(void *unused) {
    (void)unused;
    struct KeyEvent event;
    DWORD result;
    do result = wait_key(&event); while (result == ERROR_TIMEOUT);
    return result;
}

int main(void) {
    assert(sizeof(struct KeyEvent) == 8 && offsetof(struct KeyEvent, keycode) == 4);
    deny_open = true;
    assert(grab_kb() == ERROR_ACCESS_DENIED);
    assert(!listener && !stop && !ready && !unhooks);
    deny_open = false;
    assert(!grab_kb() && grab_kb() == ERROR_BUSY);
    assert(!keyHandler(-1, 0, 0));
    assert(!key(WM_KEYDOWN, 'A', LLKHF_INJECTED));
    assert(!key(WM_KEYUP, 'A', LLKHF_INJECTED | LLKHF_LOWER_IL_INJECTED));
    assert(!key(WM_KEYDOWN, 0xe9, 0));
    assert(!key(WM_MOUSEMOVE, 'A', 0));
    assert(forwarded == 5);
    struct KeyEvent event;
    assert(wait_key(&event) == ERROR_TIMEOUT);
    for (unsigned i = 0; i < capacity + 1; ++i) {
        assert(key(WM_SYSKEYDOWN, VK_LSHIFT, 0));
        assert(key(WM_KEYDOWN, 'A', 0));
        assert(key(WM_KEYDOWN, 'A', 0));
        assert(key(WM_KEYUP, 'A', 0));
        assert(key(WM_SYSKEYUP, VK_LSHIFT, 0));
        assert(!wait_key(&event) && !event.type && event.keycode == VK_LSHIFT);
        assert(!wait_key(&event) && !event.type && event.keycode == 'A');
        assert(!wait_key(&event) && !event.type && event.keycode == 'A');
        assert(!wait_key(&event) && event.type && event.keycode == 'A');
        assert(!wait_key(&event) && event.type && event.keycode == VK_LSHIFT);
    }
    HANDLE reader = CreateThread(NULL, 0, read_until_closed, NULL, 0, NULL);
    assert(reader);
    release_kb();
    assert(WaitForSingleObject(reader, 2000) == WAIT_OBJECT_0);
    DWORD result;
    assert(GetExitCodeThread(reader, &result) && result == ERROR_OPERATION_ABORTED);
    CloseHandle(reader);
    assert(unhooks == 1);
    assert(!grab_kb());
    for (int i = 0; i < capacity; ++i) assert(key(WM_KEYDOWN, 'A', 0));
    assert(!key(WM_KEYUP, 'A', 0));
    assert(wait_key(&event) == ERROR_BUFFER_OVERFLOW);
    release_kb();
    assert(!grab_kb() && wait_key(&event) == ERROR_TIMEOUT);
    release_kb();
    release_kb();
    assert(unhooks == 3);

    struct KeyEvent shift = {0, VK_LSHIFT}, a = {0, 'A'}, b = {0, 'B'};
    assert(!sendKey(&shift) && !sendKey(&a) && !sendKey(&a));
    deny_send = true;
    assert(sendKey(&b) == ERROR_ACCESS_DENIED);
    deny_send = false;
    assert(!release_keys() && !release_keys() && sent == 5);
    assert(output[3].wVk == 'A' && output[3].dwFlags == KEYEVENTF_KEYUP);
    assert(output[4].wVk == VK_LSHIFT && output[4].dwFlags == KEYEVENTF_KEYUP);
    assert(!sendKey(&b));
    b.type = 1;
    assert(!sendKey(&b) && !release_keys() && sent == 7);
    return 0;
}
