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
#include "selector.hpp"

#if MAC_OS_X_VERSION_MAX_ALLOWED < 120000
    #define kIOMainPortDefault kIOMasterPortDefault
#endif

int init_sink(void);
int exit_sink(void);

// Layout shared with MacKeyEvent.
struct KeyEvent {
    uint64_t type;
    uint32_t page;
    uint32_t usage;
};

static std::thread listener;
static std::atomic<bool> stopped{false};
static std::mutex queue_lock;
static std::condition_variable changed;
static std::deque<KeyEvent> events;

static void print_iokit_error(const char *name, int result = 0) {
    std::cerr << name << " error";
    if (result) std::cerr << ": " << mach_error_string(result);
    std::cerr << std::endl;
}

static void stop_input() {
    stopped = true;
    changed.notify_all();
}

static void input_callback(void *, IOReturn result, void *, IOHIDValueRef value) {
    if (result != kIOReturnSuccess || !value) {
        print_iokit_error("IOHID input", result);
        stop_input();
        return;
    }
    auto element = IOHIDValueGetElement(value);
    std::lock_guard<std::mutex> lock(queue_lock);
    // Never block the removal callback or silently drop a key-up.
    if (events.size() >= 4096) {
        print_iokit_error("IOHID input queue overflow");
        stop_input();
        return;
    }
    events.push_back({static_cast<uint64_t>(IOHIDValueGetIntegerValue(value)),
                      IOHIDElementGetUsagePage(element), IOHIDElementGetUsage(element)});
    changed.notify_one();
}

extern "C" int wait_key(KeyEvent *event) {
    std::unique_lock<std::mutex> lock(queue_lock);
    changed.wait_for(lock, std::chrono::milliseconds(100),
                     [] { return stopped || !events.empty(); });
    if (stopped) return -1;
    if (events.empty()) return 0;
    *event = events.front();
    events.pop_front();
    return 1;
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
    DeviceSelector selector;
    bool sink_started = false;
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
            if (!self.devices.count(service) && self.selector.matches(describe_keyboard(service)))
                candidates.push_back(service);
            else
                IOObjectRelease(service);
        }
        if (!IOIteratorIsValid(iter)) {
            print_iokit_error("Keyboard inventory changed during enumeration; retry");
            stop_input();
        }
        if (self.selector.exact()) {
            switch (selection(self.devices.size() + candidates.size())) {
            case Selection::missing:
                print_iokit_error("Keyboard missing; check list-keyboards");
                stop_input();
                break;
            case Selection::ambiguous:
                print_iokit_error("Ambiguous keyboard; select one current registry ID");
                stop_input();
                break;
            case Selection::unique:
                break;
            }
        }
        // Never hold a physical keyboard while waiting for DriverKit. A
        // missing or ambiguous exact selector must not create a sink either.
        if (!stopped && !self.sink_started) {
            self.sink_started = true;
            if (init_sink() != 0) stop_input();
        }
        for (auto service : candidates) {
            if (!stopped && !self.seize(service) && self.selector.exact()) stop_input();
            IOObjectRelease(service);
        }
    }

    static void terminated(void *context, io_iterator_t iter) {
        auto &self = *static_cast<Monitor *>(context);
        while (auto service = IOIteratorNext(iter)) {
            if (self.devices.count(service)) {
                self.close_device(service);
                if (self.selector.exact()) stop_input();
            }
            IOObjectRelease(service);
        }
    }

public:
    explicit Monitor(DeviceSelector requested) : selector(std::move(requested)) {}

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
        result = IOServiceAddMatchingNotification(port, kIOMatchedNotification,
                                                   match, matched, this, &arrivals);
        if (result != KERN_SUCCESS) {
            print_iokit_error("Register keyboard arrivals", result);
            return false;
        }
        matched(this, arrivals);
        if (stopped) {
            if (sink_started) exit_sink();
            return false;
        }
        return true;
    }
};

static void monitor_kb(DeviceSelector selector, std::promise<bool> ready) {
    Monitor monitor(std::move(selector));
    bool started = monitor.start();
    ready.set_value(started);
    while (started && !stopped) {
        if (CFRunLoopRunInMode(kCFRunLoopDefaultMode, 0.1, true) == kCFRunLoopRunFinished)
            stop_input();
    }
}

extern "C" int grab_kb(const char *product, uint64_t id, uint16_t vendor,
                       uint16_t product_id, const char *serial) {
    DeviceSelector selector{id, vendor, product_id, serial ? serial : "",
                            product ? product : "", serial != nullptr, product != nullptr};
    stopped = false;
    events.clear();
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
    stop_input();
    if (listener.joinable()) listener.join();
    return exit_sink();
}
