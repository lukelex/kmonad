#include "../c_src/mac/keyio_mac.hpp"
#include <cassert>

// Exercise actual notification registration and teardown without requiring a
// keyboard, input permission, or a virtual output driver on the CI runner.
static int starts, exits;
int init_sink() { return ++starts == 1; }
int exit_sink() { ++exits; return 0; }

int main() {
    assert(grab_kb(nullptr, UINT64_MAX, 0, 0, nullptr) != 0);
    assert(grab_kb(nullptr, 0, 0, 0, "kmonad-missing-test-device") != 0);
    assert(starts == 0 && exits == 0);
    // Legacy name mode supports hotplug even if no keyboard matches yet.
    // A failed sink must unwind the listener and exactly one sink lifetime.
    assert(grab_kb("kmonad-missing-test-device", 0, 0, 0, nullptr) != 0);
    assert(starts == 1 && exits == 1);
    assert(!listener.joinable());
    assert(release_kb() == 0 && exits == 1);
    for (int i = 2; i <= 5; ++i) {
        assert(grab_kb("kmonad-missing-test-device", 0, 0, 0, nullptr) == 0);
        assert(grab_kb("kmonad-missing-test-device", 0, 0, 0, nullptr) != 0);
        assert(starts == i && listener.joinable());
        assert(release_kb() == 0 && release_kb() == 0);
        assert(exits == i && !listener.joinable());
    }
}
