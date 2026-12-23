#include <stdint.h>
extern int64_t evaluate(int64_t);
extern unsigned fixture_events(void);

int main(void) { return fixture_events() == 1 && evaluate(0) == 42 ? 0 : 1; }
