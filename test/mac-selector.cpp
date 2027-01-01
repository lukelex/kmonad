#include "../c_src/mac/capture.hpp"
#include <cassert>
#include <initializer_list>
#include <future>
#include <thread>

static Selection select_devices(const DeviceSelector &selector,
                                std::initializer_list<Keyboard> devices) {
    size_t count = 0;
    for (const auto &device : devices) count += selector.matches(device);
    return selection(count);
}

static void test_selectors() {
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
    assert(!registry.matches({0, 123, 456, "001", "Model", false}));
    assert(!serial.matches({0, 123, 456, "001", "Model", false}));
    assert(!serial.matches({90, -1, -1, "001", "Model", false}));
}

static void test_capture() {
    using R = CaptureResult;
    const DeviceSelector serial{0, 123, 456, "001", "", true, false};
    const std::vector<int> none{}, one{17}, two{17, 19};
    int starts = 0;
    std::vector<int> opened;
    auto start = [&] { ++starts; return true; };
    auto seize = [&](int key) { opened.push_back(key); return key == 17; };
    Capture exact(serial);
    assert(exact.stop_on_removal());
    assert(exact.arrive(false, 0, one, start, seize) == R::invalid);
    assert(exact.arrive(true, 0, none, start, seize) == R::missing);
    assert(exact.arrive(true, 0, two, start, seize) == R::ambiguous);
    assert(!exact.has_sink() && starts == 0 && opened.empty());
    Capture failed(serial);
    assert(failed.arrive(true, 0, one, [] { return false; }, seize) == R::output_failed);
    assert(failed.has_sink() && opened.empty());
    Capture busy(serial);
    assert(busy.arrive(true, 0, one, start, [](int) { return false; }) == R::open_failed);
    assert(busy.has_sink());
    assert(exact.arrive(true, 0, one, start, seize) == R::ready);
    assert(exact.arrive(true, 1, none, start, seize) == R::ready);
    assert(exact.arrive(true, 1, one, start, seize) == R::ambiguous);
    assert(starts == 2 && opened == one);
    Capture legacy(DeviceSelector{});
    assert(!legacy.stop_on_removal());
    assert(legacy.arrive(true, 0, none, start, seize) == R::ready);
    opened.clear();
    assert(legacy.arrive(true, 0, two, start, seize) == R::ready);
    assert(starts == 3 && opened == two);
}

static void test_queue() {
    InputQueue queue;
    KeyEvent event{9, 9, 9};
    assert(queue.read(event) == 0 && event.type == 9);
    auto reader = std::async(std::launch::async, [&] {
        for (unsigned i = 0; i < 2048; ++i) {
            int result;
            do result = queue.read(event); while (result == 0);
            assert(result == 1 && event.type == i % 2 && event.page == 7 && event.usage == i);
        }
    });
    for (unsigned i = 0; i < 2048; ++i) assert(queue.push({i % 2, 7, i}));
    assert(reader.wait_for(std::chrono::seconds(5)) == std::future_status::ready);
    reader.get();
    auto blocked = std::async(std::launch::async, [&] {
        int result;
        do result = queue.read(event); while (result == 0);
        return result;
    });
    queue.stop();
    assert(blocked.get() == -1 && !queue.push({1, 7, 4}));
    queue.reset();
    assert(queue.push({1, 7, 225})); // held Shift on disconnect
    queue.stop();
    assert(queue.read(event) == -1);
    queue.reset();
    for (int i = 0; i < 4096; ++i) assert(queue.push({1, 7, 4}));
    assert(!queue.push({0, 7, 4}) && queue.stopped());
    assert(queue.read(event) == -1);
    queue.reset();
    assert(queue.push({0, 7, 5}));
    assert(queue.read(event) == 1 && event.usage == 5 && event.type == 0);
}

int main() {
    test_selectors();
    test_capture();
    test_queue();
}
