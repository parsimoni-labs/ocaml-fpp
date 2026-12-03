Run the timeout1 unikernel (race between 0-3s random delay and 2s timeout).

  $ strip() { sed 's/^[^ ]*: //'; }
  $ ./unix/main.exe 2>&1 | strip | grep -cE "(Cancelled|Returned)"
  1
