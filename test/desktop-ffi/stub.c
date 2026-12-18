// Deterministic stand-ins for the OS entry points. Exercise actual Haskell
// acquisition, pointer layout, cancellation and shutdown on Linux.
#include <stdint.h>
#include <string.h>
#include <unistd.h>

enum { normal, denied, disconnected, idle, send_error, release_error };
static int mode, reads, writes, closes, resets;
void configure(int scenario) {
    mode = scenario;
    reads = writes = closes = resets = 0;
}
int close_count(void) { return closes; }
int write_count(void) { return writes; }
int reset_count(void) { return resets; }

#ifdef TEST_MAC
struct event { uint64_t type; uint32_t page, usage; };
int grab_kb(const char *name, uint64_t id, uint16_t vendor, uint16_t product, const char *serial) {
    if (name || id || vendor != 123 || product != 456 ||
        !serial || strcmp(serial, "00\xc3\xa9")) return 1;
    return mode == denied;
}
int release_kb(void) { ++closes; return mode == release_error; }
int wait_key(struct event *event) {
    if (mode == idle || !reads++) { usleep(10000); return 0; }
    if (mode == disconnected) return -1;
    *event = (struct event){reads % 2 == 0, 7, 4};
    return 1;
}
int send_key(const struct event *event) {
    if (mode == send_error || event->page != 7 || event->usage != 4 ||
        event->type != (writes == 0)) return 1;
    ++writes;
    return 0;
}
#else
struct event { uint8_t type; uint32_t vk; };
uint32_t grab_kb(void) { return mode == denied ? 5 : 0; }
void release_kb(void) { ++closes; }
uint32_t wait_key(struct event *event) {
    if (mode == idle || !reads++) { usleep(10000); return 1460; }
    if (mode == disconnected) return 995;
    *event = (struct event){reads % 2, 0x41};
    return 0;
}
uint32_t sendKey(const struct event *event) {
    if (mode == send_error || event->vk != 0x41 || event->type != (writes != 0)) return 5;
    ++writes;
    return 0;
}
uint32_t release_keys(void) { ++resets; return mode == release_error ? 5 : 0; }
#endif
