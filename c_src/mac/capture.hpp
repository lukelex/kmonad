#pragma once
#include "selector.hpp"
#include <atomic>
#include <chrono>
#include <condition_variable>
#include <deque>
#include <mutex>
#include <vector>

// Shared with MacKeyEvent.
struct KeyEvent {
    uint64_t type;
    uint32_t page;
    uint32_t usage;
};

// One listener, one Haskell reader. Stop discards pending events: after
// removal we must never deliver a late press without its matching release.
class InputQueue {
    std::mutex lock;
    std::condition_variable changed;
    std::deque<KeyEvent> events;
    std::atomic<bool> closed{false};
public:
    bool stopped() const { return closed; }

    void reset() {
        std::lock_guard<std::mutex> guard(lock);
        events.clear();
        closed = false;
    }

    void stop() {
        {
            std::lock_guard<std::mutex> guard(lock);
            closed = true;
        }
        changed.notify_all();
    }

    bool push(KeyEvent event) {
        std::lock_guard<std::mutex> guard(lock);
        if (closed) return false;
        if (events.size() >= 4096) {
            closed = true;
            changed.notify_all();
            return false;
        }
        events.push_back(event);
        changed.notify_one();
        return true;
    }

    int read(KeyEvent &event) {
        std::unique_lock<std::mutex> guard(lock);
        changed.wait_for(guard, std::chrono::milliseconds(100),
                         [this] { return closed || !events.empty(); });
        if (closed) return -1;
        if (events.empty()) return 0;
        event = events.front();
        events.pop_front();
        return 1;
    }
};

enum class CaptureResult { ready, missing, ambiguous, invalid, output_failed, open_failed };

// Only the listener thread changes ownership. The platform retains the
// service handles while this policy decides whether a batch may be opened.
class Capture {
    DeviceSelector selector;
    bool sink_started = false;
public:
    explicit Capture(DeviceSelector requested) : selector(std::move(requested)) {}

    bool matches(const Keyboard &keyboard) const { return selector.matches(keyboard); }
    bool stop_on_removal() const { return selector.exact(); }
    bool has_sink() const { return sink_started; }

    template<class Service, class Start, class Seize>
    CaptureResult arrive(bool valid, std::size_t owned, const std::vector<Service> &candidates,
                         Start start, Seize seize) {
        if (!valid) return CaptureResult::invalid;
        if (selector.exact()) {
            switch (selection(owned + candidates.size())) {
            case Selection::missing: return CaptureResult::missing;
            case Selection::ambiguous: return CaptureResult::ambiguous;
            case Selection::unique: break;
            }
        }
        if (!sink_started) {
            sink_started = true;
            if (!start()) return CaptureResult::output_failed;
        }
        for (auto service : candidates) {
            if (!seize(service) && selector.exact()) return CaptureResult::open_failed;
        }
        return CaptureResult::ready;
    }
};
