/* Local picomemo regressions.  Synthetic stores only; never print material.
 * The CBC fault is linked only into this standalone test executable.  The
 * Makefile renames the driver call in omemo.c and maps __real_* to the real
 * backend, so the test works with either crypto backend. */
#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "picomemo/driver.h"

static int fail_cbc;
static uint64_t rng_state = 0x9e3779b97f4a7c15ULL;

/* picomemo's weak omemoRandom only supports Linux; give standalone C tests
 * a deterministic callback so native-check runs on macOS and BSD too. */
static int test_random(void *p, size_t n) {
  uint8_t *out = p;
  for (size_t i = 0; i < n; i++) {
    uint64_t x = (rng_state += 0x9e3779b97f4a7c15ULL);
    x = (x ^ (x >> 30)) * 0xbf58476d1ce4e5b9ULL;
    x = (x ^ (x >> 27)) * 0x94d049bb133111ebULL;
    out[i] = (uint8_t)(x ^ (x >> 31));
  }
  return 0;
}

int __real_omemoDriverAesEncrypt(omemoKey k, size_t n, uint8_t iv[static 16],
                                 const uint8_t *s, uint8_t *d);
int __wrap_omemoDriverAesEncrypt(omemoKey k, size_t n, uint8_t iv[static 16],
                                 const uint8_t *s, uint8_t *d) {
  if (fail_cbc) {
    /* A failed backend may already have written partial output. */
    memset(d, 0xa5, n);
    return OMEMO_ECRYPTO;
  }
  return __real_omemoDriverAesEncrypt(k, n, iv, s, d);
}

static void encrypt_failure(void) {
  struct omemoStore alice, bob;
  struct omemoSession sender = {0}, receiver = {0}, before;
  omemoSerializedKey spk, ik, pk;
  struct omemoKeyMessage msg, empty = {0};
  uint8_t key[32] = {0}, out[32];
  assert(!omemoSetupStore(&alice));
  assert(!omemoSetupStore(&bob));
  omemoSerializeKey(spk, bob.cursignedprekey.kp.pub);
  omemoSerializeKey(ik, bob.identity.pub);
  omemoSerializeKey(pk, bob.prekeys[0].kp.pub);
  assert(!omemoInitiateSession(&sender, &alice, bob.cursignedprekey.sig,
                              spk, ik, pk, bob.cursignedprekey.id,
                              bob.prekeys[0].id));
  /* Check both the first message and a subsequent chain advance. */
  for (int i = 0; i < 2; i++) {
    memcpy(&before, &sender, sizeof before);
    memset(&msg, 0xa5, sizeof msg);
    fail_cbc = 1;
    int rc = omemoEncryptKey(&sender, &msg, key, sizeof key);
    fail_cbc = 0;
    assert(rc == OMEMO_ECRYPTO);
    assert(!memcmp(&before, &sender, sizeof sender));
    assert(!memcmp(&empty, &msg, sizeof msg));
    assert(!omemoEncryptKey(&sender, &msg, key, sizeof key));
    size_t n = sizeof out;
    assert(!omemoDecryptKey(&receiver, &bob, out, &n,
                           msg.isprekey, msg.p, msg.n));
    assert(n == sizeof key && !memcmp(out, key, n));
  }
}

static void store_roundtrip(void) {
  struct omemoStore store, restored = {0};
  assert(!omemoSetupStore(&store));
  for (int i = 0; i < 28; i++) {
    memset(&store.prekeys[0], 0, sizeof store.prekeys[0]);
    assert(!omemoRefillPreKeys(&store));
  }
  assert(store.pkcounter == 128);
  size_t n = omemoGetSerializedStoreSize(&store);
  uint8_t *blob = malloc(n), *copy = malloc(n);
  assert(blob && copy);
  omemoSerializeStore(blob, &store);
  assert(!omemoDeserializeStore(blob, n, &restored));
  assert(omemoGetSerializedStoreSize(&restored) == n);
  omemoSerializeStore(copy, &restored);
  assert(!memcmp(blob, copy, n));
  /* A repeated entry cannot extend past the enclosing input. */
  assert(omemoDeserializeStore(blob, n - 1, &restored) == OMEMO_EPROTOBUF);
  /* The identity private key still has a fixed schema length of 32. */
  assert(blob[2] == 0x12 && blob[3] == 32);
  blob[3] = 31;
  assert(omemoDeserializeStore(blob, n, &restored) == OMEMO_EPROTOBUF);
  free(copy);
  free(blob);
}

int main(int argc, char **argv) {
  assert(argc == 2);
  omemoSetCallbacks(NULL, NULL, test_random);
  if (!strcmp(argv[1], "encrypt"))
    encrypt_failure();
  else {
    assert(!strcmp(argv[1], "store"));
    store_roundtrip();
  }
  puts("picomemo regression passed");
  return 0;
}
