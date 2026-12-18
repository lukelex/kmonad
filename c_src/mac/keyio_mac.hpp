#include <IOKit/hid/IOHIDLib.h>
#include <IOKit/hidsystem/IOHIDShared.h>
#include <AvailabilityMacros.h>
#include <mach/mach_error.h>
#include <atomic>
#include <chrono>
#include <condition_variable>
#include <cstdlib>
#include <deque>
#include <future>
#include <iostream>
#include <map>
#include <mutex>
#include <thread>
#include <vector>
#include "keyboard-properties.h"
#include "capture.hpp"

#if MAC_OS_X_VERSION_MAX_ALLOWED < 120000
    #define kIOMainPortDefault kIOMasterPortDefault
#endif

int init_sink(void);
int exit_sink(void);

static std::thread listener;
static std::mutex lifetime;
static InputQueue input_queue;

static void print_iokit_error(const char *name, int result = 0) {
    std::cerr << name << " error";
    if (result) std::cerr << ": " << mach_error_string(result);
    std::cerr << std::endl;
}

static void stop_input() {
    input_queue.stop();
}

static void input_callback(void *, IOReturn result, void *, IOHIDValueRef value) {
    if (result != kIOReturnSuccess || !value) {
        print_iokit_error("IOHID input", result);
        stop_input();
        return;
    }
    auto element = IOHIDValueGetElement(value);
    if (!input_queue.push({static_cast<uint64_t>(IOHIDValueGetIntegerValue(value)),
                           IOHIDElementGetUsagePage(element), IOHIDElementGetUsage(element)}))
        print_iokit_error("IOHID input queue full or closed");
}

extern "C" int wait_key(KeyEvent *event) {
    return input_queue.read(*event);
}

static Keyboard describe_keyboard(io_service_t service) {
    char product[1024], serial[1024];
    keyboard_string(service, CFSTR(kIOHIDProductKey), product, sizeof(product));
    keyboard_string(service, CFSTR(kIOHIDSerialNumberKey), serial, sizeof(serial));
    uint64_t id = 0;
    if (IORegistryEntryGetRegistryEntryID(service, &id) != KERN_SUCCESS) id = 0;
    return {id, keyboard_number(service, CFSTR(kIOHIDVendorIDKey)),
            keyboard_number(service, CFSTR(kIOHIDProductIDKey)), serial, product,
            keyboard_virtual(service, product)};
}

// All IOKit objects live on the listener thread. Keep a send right for
// each seized service until removal so its Mach port name cannot be reused.
class Monitor {
    Capture capture;
    IONotificationPortRef port = nullptr;
    io_iterator_t arrivals = IO_OBJECT_NULL, removals = IO_OBJECT_NULL;
    std::map<io_service_t, IOHIDDeviceRef> devices;

    void close_device(io_service_t service) {
        auto device = devices.at(service);
        IOHIDDeviceUnscheduleFromRunLoop(device, CFRunLoopGetCurrent(), kCFRunLoopDefaultMode);
        IOHIDDeviceClose(device, kIOHIDOptionsTypeSeizeDevice);
        CFRelease(device);
        IOObjectRelease(service);
        devices.erase(service);
    }

    bool seize(io_service_t service) {
        auto device = IOHIDDeviceCreate(kCFAllocatorDefault, service);
        if (!device) {
            print_iokit_error("IOHIDDeviceCreate");
            return false;
        }
        auto result = IOHIDDeviceOpen(device, kIOHIDOptionsTypeSeizeDevice);
        if (result != kIOReturnSuccess) {
            if (result == kIOReturnExclusiveAccess || result == kIOReturnBusy)
                print_iokit_error("Keyboard busy; stop the other grabber", result);
            else if (result == kIOReturnNotPermitted || result == kIOReturnNotPrivileged)
                print_iokit_error("Keyboard access denied; check Input Monitoring and privileges", result);
            else
                print_iokit_error("IOHIDDeviceOpen", result);
            CFRelease(device);
            return false;
        }
        IOObjectRetain(service);
        devices.emplace(service, device);
        IOHIDDeviceRegisterInputValueCallback(device, input_callback, nullptr);
        IOHIDDeviceScheduleWithRunLoop(device, CFRunLoopGetCurrent(), kCFRunLoopDefaultMode);
        return true;
    }

    static void matched(void *context, io_iterator_t iter) {
        auto &self = *static_cast<Monitor *>(context);
        std::vector<io_service_t> candidates;
        while (auto service = IOIteratorNext(iter)) {
            if (!self.devices.count(service) && self.capture.matches(describe_keyboard(service)))
                candidates.push_back(service);
            else
                IOObjectRelease(service);
        }
        auto result = self.capture.arrive(IOIteratorIsValid(iter), self.devices.size(), candidates,
            [] { return init_sink() == 0; },
            [&self](io_service_t service) { return !input_queue.stopped() && self.seize(service); });
        for (auto service : candidates) IOObjectRelease(service);
        switch (result) {
        case CaptureResult::ready: return;
        case CaptureResult::invalid:
            print_iokit_error("Keyboard inventory changed during enumeration; retry");
            break;
        case CaptureResult::missing:
            print_iokit_error("Keyboard missing; check list-keyboards");
            break;
        case CaptureResult::ambiguous:
            print_iokit_error("Ambiguous keyboard; select one current registry ID");
            break;
        case CaptureResult::open_failed:
        case CaptureResult::output_failed: break; // already diagnosed by the backend
        }
        stop_input();
    }

    static void terminated(void *context, io_iterator_t iter) {
        auto &self = *static_cast<Monitor *>(context);
        while (auto service = IOIteratorNext(iter)) {
            if (self.devices.count(service)) {
                self.close_device(service);
                if (self.capture.stop_on_removal()) stop_input();
            }
            IOObjectRelease(service);
        }
        if (!IOIteratorIsValid(iter)) {
            print_iokit_error("Lost keyboard removal notification");
            stop_input();
        }
    }

public:
    explicit Monitor(DeviceSelector requested) : capture(std::move(requested)) {}

    ~Monitor() {
        while (!devices.empty()) close_device(devices.begin()->first);
        if (arrivals) IOObjectRelease(arrivals);
        if (removals) IOObjectRelease(removals);
        if (port) IONotificationPortDestroy(port);
    }

    bool start() {
        port = IONotificationPortCreate(kIOMainPortDefault);
        if (!port) return false;
        auto source = IONotificationPortGetRunLoopSource(port);
        if (!source) return false;
        CFRunLoopAddSource(CFRunLoopGetCurrent(), source, kCFRunLoopDefaultMode);
        auto match = IOServiceMatching(kIOHIDDeviceKey);
        if (!match) return false;
        int page = kHIDPage_GenericDesktop, usage = kHIDUsage_GD_Keyboard;
        auto pageValue = CFNumberCreate(nullptr, kCFNumberIntType, &page);
        auto usageValue = CFNumberCreate(nullptr, kCFNumberIntType, &usage);
        CFDictionarySetValue(match, CFSTR(kIOHIDDeviceUsagePageKey), pageValue);
        CFDictionarySetValue(match, CFSTR(kIOHIDDeviceUsageKey), usageValue);
        CFRelease(pageValue);
        CFRelease(usageValue);

        // Arm removals before taking the initial snapshot. Each registration
        // consumes one reference to the matching dictionary.
        CFRetain(match);
        auto result = IOServiceAddMatchingNotification(port, kIOTerminatedNotification,
                                                       match, terminated, this, &removals);
        if (result != KERN_SUCCESS) {
            CFRelease(match);
            print_iokit_error("Register keyboard removals", result);
            return false;
        }
        terminated(this, removals);
        if (input_queue.stopped()) {
            CFRelease(match);
            return false;
        }
        result = IOServiceAddMatchingNotification(port, kIOMatchedNotification,
                                                   match, matched, this, &arrivals);
        if (result != KERN_SUCCESS) {
            print_iokit_error("Register keyboard arrivals", result);
            return false;
        }
        matched(this, arrivals);
        if (input_queue.stopped()) {
            if (capture.has_sink()) exit_sink();
            return false;
        }
        return true;
    }
};

static void monitor_kb(DeviceSelector selector, std::promise<bool> ready) {
    Monitor monitor(std::move(selector));
    bool started = monitor.start();
    ready.set_value(started);
    while (started && !input_queue.stopped()) {
        if (CFRunLoopRunInMode(kCFRunLoopDefaultMode, 0.1, true) == kCFRunLoopRunFinished)
            stop_input();
    }
}

extern "C" int grab_kb(const char *product, uint64_t id, uint16_t vendor,
                       uint16_t product_id, const char *serial) {
    std::lock_guard<std::mutex> lock(lifetime);
    if (listener.joinable()) return 1;
    DeviceSelector selector{id, vendor, product_id, serial ? serial : "",
                            product ? product : "", serial != nullptr, product != nullptr};
    input_queue.reset();
    std::promise<bool> ready;
    auto started = ready.get_future();
    listener = std::thread(monitor_kb, std::move(selector), std::move(ready));
    if (!started.get()) {
        listener.join();
        return 1;
    }
    return 0;
}

extern "C" int release_kb() {
    std::lock_guard<std::mutex> lock(lifetime);
    if (!listener.joinable()) return 0;
    stop_input();
    listener.join();
    return exit_sink();
}
