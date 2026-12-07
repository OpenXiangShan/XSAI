#include "evu_intrinsics.h"

/* Deliberately compiled separately from the first EVU_SYNC() caller. */
void evu_sync_peer(void) {
  EVU_SYNC();
}
