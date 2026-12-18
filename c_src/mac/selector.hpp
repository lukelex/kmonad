#pragma once
#include <cstdint>
#include <cstddef>
#include <string>

struct Keyboard {
    uint64_t id;
    int vendor, product_id;
    std::string serial, product;
    bool virtual_device;
};

struct DeviceSelector {
    uint64_t id;
    int vendor, product_id;
    std::string serial, product;
    bool by_serial, by_product;

    bool exact() const { return id || by_serial; }

    bool matches(const Keyboard &device) const {
        if (device.virtual_device || (exact() && !device.id)) return false;
        if (id) return id == device.id;
        if (by_serial) {
            return !serial.empty() && device.vendor == vendor
                && device.product_id == product_id && device.serial == serial;
        }
        return !by_product || device.product == product;
    }
};

// Count services, not distinct strings or IDs. Composite keyboards can
// expose multiple keyboard services with identical identifying properties.
enum class Selection { missing, unique, ambiguous };

inline Selection selection(std::size_t matches) {
    return matches == 0 ? Selection::missing :
           matches == 1 ? Selection::unique : Selection::ambiguous;
}
