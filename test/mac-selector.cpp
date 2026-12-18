#include "../c_src/mac/selector.hpp"
#include <cassert>
#include <initializer_list>

static Selection select_devices(const DeviceSelector &selector,
                                std::initializer_list<Keyboard> devices) {
    size_t count = 0;
    for (const auto &device : devices) count += selector.matches(device);
    return selection(count);
}

int main() {
    Keyboard first{42, 123, 456, "001", "Model", false};
    Keyboard second{43, 123, 456, "002", "Model", false};
    DeviceSelector serial{0, 123, 456, "001", "", true, false};
    DeviceSelector registry{42, 0, 0, "", "", false, false};
    DeviceSelector product{0, 0, 0, "", "Model", false, true};
    DeviceSelector all{};
    assert(select_devices(product, {first, second}) == Selection::ambiguous);
    assert(select_devices(serial, {second, first}) == Selection::unique);
    assert(!serial.matches(second) && serial.matches(first));
    assert(select_devices(registry, {first, first}) == Selection::ambiguous);
    assert(select_devices(registry, {second}) == Selection::missing);
    second.serial = first.serial;
    assert(select_devices(serial, {first, second}) == Selection::ambiguous);
    assert(!registry.matches(second));
    second.virtual_device = true;
    assert(!serial.matches(second) && !product.matches(second) && !all.matches(second));
    second.id = first.id;
    assert(!registry.matches(second));
    first.serial.clear();
    assert(!serial.matches(first) && registry.matches(first));
    first.serial = "001";
    first.vendor++;
    assert(!serial.matches(first));
    first.vendor--;
    first.product_id++;
    assert(!serial.matches(first));
}
