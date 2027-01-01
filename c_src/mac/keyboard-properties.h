#pragma once
#include <IOKit/hid/IOHIDLib.h>
#include <string.h>
#include <stdbool.h>

// Use the same service (not a USB ancestor) for enumeration and capture.
static bool keyboard_string(io_service_t device, CFStringRef key, char *out, size_t size) {
    CFTypeRef value = IORegistryEntryCreateCFProperty(device, key, NULL, 0);
    bool ok = value && CFGetTypeID(value) == CFStringGetTypeID()
        && CFStringGetCString((CFStringRef)value, out, size, kCFStringEncodingUTF8);
    if (ok) {
        // A C string prefix must never match a longer serial containing NUL.
        CFStringRef copy = CFStringCreateWithCString(NULL, out, kCFStringEncodingUTF8);
        ok = copy && CFEqual(copy, value);
        if (copy) CFRelease(copy);
    }
    if (value) CFRelease(value);
    if (!ok) out[0] = 0;
    return ok;
}

static int keyboard_number(io_service_t device, CFStringRef key) {
    CFTypeRef value = IORegistryEntryCreateCFProperty(device, key, NULL, 0);
    int result;
    bool ok = value && CFGetTypeID(value) == CFNumberGetTypeID()
        && CFNumberGetValue((CFNumberRef)value, kCFNumberIntType, &result);
    if (value) CFRelease(value);
    return ok ? result : -1;
}

static bool keyboard_virtual(io_service_t device, const char *product) {
    char transport[128];
    keyboard_string(device, CFSTR(kIOHIDTransportKey), transport, sizeof(transport));
    CFTypeRef flag = IORegistryEntryCreateCFProperty(device, CFSTR("VirtualHIDDevice"), NULL, 0);
    bool marked = flag && !CFEqual(flag, kCFBooleanFalse);
    if (flag) CFRelease(flag);
    return marked || !strcmp(transport, "Virtual") || !strncmp(product, "Karabiner ", 10);
}
