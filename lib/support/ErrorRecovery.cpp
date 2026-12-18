#include "support/ErrorRecovery.h"
#include "support/ANSITerminal.h"
#include "support/Debug.h"
#include "support/SmallVec.h"
#include <cstdio>

SmallVec<CallableRef<void()>, 16> fatalErrorCallbacks;

const char *lastFatalReason;
const char *last_fatal_error_reason() { return lastFatalReason; }

__attribute__((noreturn)) void report_fatal_error(const char *reason) {
  lastFatalReason = reason;
  fprintf(stderr, "%s%serror: %s%s\n%s", stderrBold(), stderrRed(),
          stderrWhite(), reason, stderrReset());
  fflush(stderr);
  for (auto cb : Range{fatalErrorCallbacks}.reverse())
    cb();
  using namespace dyno;
  DYNO_DBG_RUN(abort());
  exit(-1);
}

__attribute__((noreturn)) void report_fatal_error() {
  for (auto cb : Range{fatalErrorCallbacks}.reverse())
    cb();
  using namespace dyno;
  DYNO_DBG_RUN(abort());
  exit(-1);
}

__attribute__((noreturn)) void report_fatal_error(const std::string &reason) {
  report_fatal_error(reason.c_str());
}

void push_fatal_error_callback(CallableRef<void()> cb) {
  fatalErrorCallbacks.emplace_back(cb);
}
void pop_fatal_error_callback() { fatalErrorCallbacks.pop_back(); }
