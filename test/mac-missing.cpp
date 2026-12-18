#include "../c_src/mac/keyio_mac.hpp"
#include <cassert>

// Exercise actual notification registration and teardown without requiring a
// keyboard, input permission, or a virtual output driver on the CI runner.
int init_sink() { std::abort(); }
int exit_sink() { std::abort(); }

int main() {
    assert(grab_kb(nullptr, UINT64_MAX, 0, 0, nullptr) != 0);
    assert(grab_kb(nullptr, 0, 0, 0, "kmonad-missing-test-device") != 0);
    assert(!listener.joinable());
}
