#ifndef _WIN32_WINNT
#define _WIN32_WINNT 0x0601
#endif
#include <windows.h>
#include <stdbool.h>

// Layout shared with WinKeyEvent.
struct KeyEvent {
    BYTE type;
    DWORD keycode;
};

// A hook must not block on Haskell. Fail open if the reader falls behind
// instead of dropping a key-up or waiting for Windows to remove the hook.
enum { capacity = 4096 };
static struct KeyEvent events[capacity];
static unsigned head, count;
static SRWLOCK lock = SRWLOCK_INIT;
static CONDITION_VARIABLE changed = CONDITION_VARIABLE_INIT;
static DWORD failure;
static HANDLE ready, stop, listener;

static void fail_input(DWORD error) {
    AcquireSRWLockExclusive(&lock);
    if (!failure) failure = error;
    WakeAllConditionVariable(&changed);
    ReleaseSRWLockExclusive(&lock);
}

static bool oem_key(DWORD vk) {
    return (0x92 <= vk && vk <= 0x96) || vk == 0xe1 ||
           (0xe3 <= vk && vk <= 0xe4) || (0xe6 <= vk && vk <= 0xf5);
}

static LRESULT CALLBACK keyHandler(int code, WPARAM message, LPARAM data) {
    const KBDLLHOOKSTRUCT *key = (const KBDLLHOOKSTRUCT *)data;
    if (code != HC_ACTION || (key->flags & LLKHF_INJECTED) || oem_key(key->vkCode))
        return CallNextHookEx(NULL, code, message, data);
    BYTE up;
    switch (message) {
    case WM_SYSKEYDOWN: case WM_KEYDOWN: up = 0; break;
    case WM_SYSKEYUP: case WM_KEYUP: up = 1; break;
    default: return CallNextHookEx(NULL, code, message, data);
    }
    AcquireSRWLockExclusive(&lock);
    if (count == capacity || failure) {
        if (!failure) failure = ERROR_BUFFER_OVERFLOW;
        WakeAllConditionVariable(&changed);
        ReleaseSRWLockExclusive(&lock);
        return CallNextHookEx(NULL, code, message, data);
    }
    events[(head + count) % capacity] = (struct KeyEvent){up, key->vkCode};
    ++count;
    WakeConditionVariable(&changed);
    ReleaseSRWLockExclusive(&lock);
    return 1;
}

DWORD wait_key(struct KeyEvent *event) {
    AcquireSRWLockExclusive(&lock);
    if (!count && !failure && !SleepConditionVariableSRW(&changed, &lock, 100, 0)) {
        DWORD error = GetLastError();
        if (error != ERROR_TIMEOUT && !failure) failure = error;
    }
    DWORD result = failure;
    if (!result && count) {
        *event = events[head];
        head = (head + 1) % capacity;
        --count;
    } else if (!result) {
        result = ERROR_TIMEOUT;
    }
    ReleaseSRWLockExclusive(&lock);
    return result;
}

static DWORD WINAPI run_hook(void *unused) {
    (void)unused;
    HHOOK hook = SetWindowsHookExW(WH_KEYBOARD_LL, keyHandler, NULL, 0);
    if (!hook) {
        fail_input(GetLastError());
        SetEvent(ready);
        return 0;
    }
    SetEvent(ready);
    // The owner thread installs, pumps and unhooks. A stop event works
    // even before a message queue exists or while no keys are being pressed.
    for (;;) {
        DWORD result = MsgWaitForMultipleObjectsEx(1, &stop, INFINITE, QS_ALLINPUT, MWMO_INPUTAVAILABLE);
        if (result == WAIT_OBJECT_0) break;
        if (result != WAIT_OBJECT_0 + 1) {
            fail_input(GetLastError());
            break;
        }
        MSG message;
        if (PeekMessageW(&message, NULL, 0, 0, PM_REMOVE)) {
            if (message.message == WM_QUIT) break;
            DispatchMessageW(&message);
        }
    }
    UnhookWindowsHookEx(hook);
    fail_input(ERROR_OPERATION_ABORTED);
    return 0;
}

void release_kb(void) {
    if (listener) {
        SetEvent(stop);
        WaitForSingleObject(listener, INFINITE);
        CloseHandle(listener);
    }
    if (stop) CloseHandle(stop);
    if (ready) CloseHandle(ready);
    listener = stop = ready = NULL;
}

DWORD grab_kb(void) {
    if (listener) return ERROR_BUSY;
    head = count = failure = 0;
    ready = CreateEventW(NULL, TRUE, FALSE, NULL);
    if (ready) stop = CreateEventW(NULL, TRUE, FALSE, NULL);
    if (stop) listener = CreateThread(NULL, 0, run_hook, NULL, 0, NULL);
    DWORD result;
    if (!listener || WaitForSingleObject(ready, INFINITE) != WAIT_OBJECT_0) {
        result = GetLastError();
    } else {
        AcquireSRWLockShared(&lock);
        result = failure;
        ReleaseSRWLockShared(&lock);
    }
    if (result) release_kb();
    return result;
}

// The Haskell sink serializes sends and stops repeat before cleanup.
static bool held[256];

DWORD sendKey(const struct KeyEvent *event) {
    if (!event->keycode || event->keycode >= 256 || event->type > 1)
        return ERROR_INVALID_PARAMETER;
    INPUT input = {0};
    input.type = INPUT_KEYBOARD;
    input.ki.wVk = (WORD)event->keycode;
    input.ki.dwFlags = event->type ? KEYEVENTF_KEYUP : 0;
    SetLastError(ERROR_SUCCESS);
    if (SendInput(1, &input, sizeof input) != 1) {
        DWORD error = GetLastError();
        return error ? error : ERROR_ACCESS_DENIED;
    }
    held[event->keycode] = !event->type;
    return ERROR_SUCCESS;
}

DWORD release_keys(void) {
    DWORD result = ERROR_SUCCESS;
    for (DWORD vk = 1; vk < 256; ++vk) {
        if (held[vk]) {
            struct KeyEvent up = {1, vk};
            DWORD error = sendKey(&up);
            if (error) result = error;
        }
    }
    return result;
}
