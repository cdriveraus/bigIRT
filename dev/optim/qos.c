// Declare this process HighQoS, opting it out of EcoQoS, so Windows' hybrid
// scheduler stops steering its threads to the efficiency cores.
#ifndef _WIN32_WINNT
#define _WIN32_WINNT 0x0A00
#endif
#include <windows.h>
#include <string.h>
#include <R.h>
#include <Rinternals.h>

SEXP bigirt_set_high_qos(void) {
  PROCESS_POWER_THROTTLING_STATE s;
  memset(&s, 0, sizeof(s));
  s.Version = PROCESS_POWER_THROTTLING_CURRENT_VERSION;
  s.ControlMask = PROCESS_POWER_THROTTLING_EXECUTION_SPEED;
  s.StateMask = 0;   /* control bit set, state bit clear: execution speed NOT throttled */
  BOOL ok = SetProcessInformation(GetCurrentProcess(), ProcessPowerThrottling, &s, sizeof(s));
  return ScalarInteger(ok ? 0 : (int)GetLastError());
}
