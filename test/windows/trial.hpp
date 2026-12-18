#pragma once
#include <cstdint>

namespace trial {
using Device = std::uintptr_t;
constexpr unsigned a = 0x1e, b = 0x30; // Set 1 physical positions

enum Phase { target, other, mapped, untouched, simultaneous, restored, complete };

struct Pair {
    bool down = false, released = false;
    bool accept(bool up) {
        if (released || down != up) return false;
        down = !up;
        released = up;
        return true;
    }
};

struct Counts {
    Pair original, replacement;
    bool overlap = false;

    bool accept(unsigned scan, bool up) {
        if (scan != a && scan != b) return false;
        if (!(scan == a ? original : replacement).accept(up)) return false;
        overlap |= original.down && replacement.down;
        return true;
    }

    bool finished(Phase phase) const {
        return !original.down && !replacement.down &&
               original.released == (phase != mapped) &&
               replacement.released == (phase == mapped || phase == simultaneous) &&
               (phase != simultaneous || overlap);
    }
};

// Independent assertions on three streams. Never correlate packets by time.
struct Trial {
    Phase phase = target;
    Device selected = 0, unselected = 0;
    Counts raw, application;
    Pair filtered;
    bool failed = false;

    bool active() const { return phase >= mapped && phase <= simultaneous; }

    void physical(Device device, unsigned scan, bool up) {
        if (!device) { failed = true; return; }
        if (phase == target && !selected) selected = device;
        if (phase == other && !unselected) unselected = device;
        const bool expect_other = phase == other || phase == untouched ||
            (phase == simultaneous && scan == a);
        if (selected == unselected || device != (expect_other ? unselected : selected)
            || !raw.accept(scan, up)) failed = true;
    }

    void legacy(unsigned scan, bool up) {
        if (!application.accept(scan, up)) failed = true;
    }

    void remap(bool up) {
        if (!active() || phase == untouched || !filtered.accept(up)) failed = true;
    }

    bool advance() {
        if (failed || phase == complete || !raw.finished(phase) ||
            !application.finished(phase) || filtered.down ||
            filtered.released != (phase == mapped || phase == simultaneous)) {
            failed = true;
            return false;
        }
        raw = {};
        application = {};
        filtered = {};
        phase = static_cast<Phase>(phase + 1);
        return true;
    }
};
}
