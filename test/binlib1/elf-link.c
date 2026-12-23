#include "arith.h"
extern unsigned fixture_events(void);

int main(void) { return fixture_events() == 1 && evaluate(0) == 42 ? 0 : 1; }
