#include <stdint.h>

static unsigned history;
int64_t host_add(int64_t value) { return value + 2; }
void record_event(int64_t event) { history = 10 * history + (unsigned)event; }
unsigned fixture_events(void) { return history; }
