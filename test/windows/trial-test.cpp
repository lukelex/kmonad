#include "trial.hpp"
#include <cassert>

using namespace trial;

static void tap(Trial &t, Device d, unsigned scan) {
    t.physical(d, scan, false);
    t.legacy(scan, false);
    t.physical(d, scan, true);
    t.legacy(scan, true);
}

static Trial baseline() {
    Trial t;
    tap(t, 11, a);
    assert(t.advance());
    tap(t, 22, a);
    assert(t.advance() && t.active());
    return t;
}

static Trial both() {
    Trial t = baseline();
    t.remap(false);
    t.remap(true);
    tap(t, 11, b);
    assert(t.advance());
    tap(t, 22, a);
    assert(t.advance());
    return t;
}

int main() {
    for (int order = 0; order < 4; ++order) {
        Trial t = both();
        for (int i = 0; i < 4; ++i) {
            bool up = i >= 2;
            bool selected = (i % 2) == ((order >> up) & 1);
            if (selected) t.remap(up);
            t.physical(selected ? 11 : 22, selected ? b : a, up);
            t.legacy(selected ? b : a, up);
        }
        assert(t.advance() && !t.active());
        tap(t, 11, a);
        assert(t.advance() && t.phase == complete);
    }
    Trial t;
    tap(t, 11, a);
    assert(t.advance());
    tap(t, 11, a);
    assert(!t.advance()); // same keyboard twice
    t = baseline();
    tap(t, 11, a);
    assert(!t.advance()); // leaked original
    t = baseline();
    tap(t, 11, b);
    assert(!t.advance()); // no filter evidence
    t = baseline();
    t.remap(false);
    t.remap(false);
    assert(t.failed); // repeat
    t = both();
    t.physical(22, b, false);
    assert(t.failed); // reassigned
    t = both();
    t.legacy(a, false);
    t.legacy(a, false);
    assert(t.failed); // duplicate
    t = both();
    t.remap(false);
    t.remap(true);
    tap(t, 11, b);
    tap(t, 22, a);
    assert(!t.advance()); // sequential is not simultaneous
    t = both();
    t.physical(0, a, false);
    assert(t.failed); // no device identity
    t = both();
    t.legacy(b, true);
    assert(t.failed); // unmatched release
    t = both();
    t.remap(false);
    assert(!t.advance()); // stuck
}
