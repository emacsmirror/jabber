CC ?= cc
CFLAGS += -fPIC -Wall -Wno-pointer-sign -Wno-unused-function -I.

UNAME := $(shell uname)
ifeq ($(UNAME),Darwin)
LDFLAGS += -dynamiclib -undefined dynamic_lookup
SOEXT = .dylib
else
LDFLAGS += -shared -Wl,--no-undefined
SOEXT = .so
endif

# OpenBSD's compiler driver omits libc when linking shared libraries.
ifeq ($(UNAME),OpenBSD)
LDLIBS += -lc
endif

# CRYPTO selects the picomemo crypto backend: mbedtls (default) or openssl.
CRYPTO ?= mbedtls
ifeq ($(filter $(CRYPTO),mbedtls openssl),)
$(error Unsupported CRYPTO=$(CRYPTO): use mbedtls or openssl)
endif
ifneq ($(CRYPTO),mbedtls)
ifneq ($(MBED_STATIC),)
$(warning MBED_STATIC has no effect with CRYPTO=$(CRYPTO))
endif
endif

MBED_MIN_VERSION = 3.0.0
MBED_CHECK = pkg-config --atleast-version=$(MBED_MIN_VERSION) mbedcrypto 2>/dev/null
# MBED_STATIC=1 links libmbedcrypto.a into the module, leaving only
# libc as a runtime dependency.  Use it when the build environment's
# library directory is not available to the Emacs that loads the
# module, e.g. a Nix development shell whose store paths can be
# garbage-collected, or an Emacs built against a different libc.
ifneq ($(MBED_STATIC),)
MBED_ARCHIVE = $(shell pkg-config --variable=libdir mbedcrypto 2>/dev/null)/libmbedcrypto.a
ifneq ($(UNAME),Darwin)
# Keep the archive's symbols private to the module.
MBED_HIDE = -Wl,--exclude-libs,libmbedcrypto.a
endif
MBED_FLAGS ?= $(shell test -f $(MBED_ARCHIVE) && $(MBED_CHECK) \
	&& pkg-config --cflags mbedcrypto 2>/dev/null && echo $(MBED_ARCHIVE) $(MBED_HIDE))
endif
MBED_FLAGS ?= $(shell $(MBED_CHECK) && pkg-config --cflags --libs mbedcrypto 2>/dev/null)

OPENSSL_MIN_VERSION = 3.0.0
OPENSSL_CHECK = pkg-config --atleast-version=$(OPENSSL_MIN_VERSION) libcrypto 2>/dev/null
# OpenSSL 3.0+ is required both for EVP_MAC/EVP_KDF APIs and GPLv3 license compatibility.
OPENSSL_FLAGS ?= $(shell $(OPENSSL_CHECK) && pkg-config --cflags --libs libcrypto 2>/dev/null)

ifeq ($(CRYPTO),openssl)
CRYPTO_DRIVER = picomemo/openssl.c
CRYPTO_CPPFLAGS = -DJABBER_OMEMO_OPENSSL=1
CRYPTO_FLAGS ?= $(OPENSSL_FLAGS)
else
CRYPTO_DRIVER = picomemo/mbedtls.c
CRYPTO_FLAGS ?= $(MBED_FLAGS)
endif

SRCS = jabber-omemo-core.c picomemo/omemo.c picomemo/hacl.c $(CRYPTO_DRIVER)
TARGET = jabber-omemo-core$(SOEXT)
INSTALL_DIR ?= $(if $(wildcard ../lisp),../lisp,..)
CRYPTO_STAMP = .crypto-backend

all: $(INSTALL_DIR)/$(TARGET)

# The module has a fixed name, so switching backends must invalidate it even
# when the newly selected source is older than the existing shared object.
# The stamp is rewritten only when CRYPTO changes, so normal builds stay
# incremental.
.PHONY: FORCE
FORCE:

$(CRYPTO_STAMP): FORCE
	@printf '%s:%s\n' '$(CRYPTO)' '$(MBED_STATIC)' | cmp -s - $@ 2>/dev/null || printf '%s:%s\n' '$(CRYPTO)' '$(MBED_STATIC)' > $@

$(TARGET): $(SRCS) picomemo/omemo.h picomemo/driver.h $(CRYPTO_STAMP)
ifeq ($(CRYPTO_FLAGS),)
ifeq ($(CRYPTO),mbedtls)
	$(error libmbedcrypto >= $(MBED_MIN_VERSION) not found$(if $(MBED_STATIC), (MBED_STATIC needs libmbedcrypto.a)). Install libmbedtls-dev or set CRYPTO_FLAGS manually)
else
	$(error OpenSSL libcrypto >= $(OPENSSL_MIN_VERSION) not found. Install libssl-dev (>= 3.0) or set CRYPTO_FLAGS manually)
endif
endif
	$(CC) $(CFLAGS) $(CRYPTO_CPPFLAGS) $(LDFLAGS) -o $@ $(SRCS) $(CRYPTO_FLAGS) $(LDLIBS)

$(INSTALL_DIR)/$(TARGET): $(TARGET)
	cp $< $@

# Standalone fault injection; never linked into the Emacs module.
# Rename only the picomemo driver call, so this works with either backend.
# The backend itself is linked unmodified as the "real" implementation.
# This uses the C preprocessor instead of GNU ld's nonportable --wrap option.
TEST_TARGET = omemo-c-test
CBC_TEST_OBJECT = omemo-c-test-omemo.o
$(CBC_TEST_OBJECT): picomemo/omemo.c picomemo/omemo.h picomemo/driver.h
	$(CC) $(CFLAGS) -UNDEBUG $(TEST_CFLAGS) $(CRYPTO_CPPFLAGS) \
	  -DomemoDriverAesEncrypt=__wrap_omemoDriverAesEncrypt -c -o $@ $<

$(TEST_TARGET): ../tests/omemo-c-test.c $(CBC_TEST_OBJECT) picomemo/hacl.c $(CRYPTO_DRIVER) picomemo/omemo.h picomemo/driver.h $(CRYPTO_STAMP)
	$(CC) $(CFLAGS) -UNDEBUG $(TEST_CFLAGS) $(CRYPTO_CPPFLAGS) \
	  -D__real_omemoDriverAesEncrypt=omemoDriverAesEncrypt -o $@ $< \
	  $(CBC_TEST_OBJECT) picomemo/hacl.c $(CRYPTO_DRIVER) $(CRYPTO_FLAGS) $(LDLIBS)

RANDOM_TESTS = omemo-random-test omemo-random-openbsd-test
# Linux headers can simulate Android's syscall macro, not its native ABI.
ifeq ($(UNAME),Linux)
RANDOM_TESTS += omemo-random-android-test
endif
$(RANDOM_TESTS): ../tests/omemo-random-test.c $(SRCS) picomemo/omemo.h picomemo/driver.h $(CRYPTO_STAMP)
	$(CC) $(CFLAGS) -UNDEBUG $(TEST_CFLAGS) $(CRYPTO_CPPFLAGS) \
	  $(if $(filter omemo-random-openbsd-test,$@),-DTEST_OPENBSD) \
	  $(if $(filter omemo-random-android-test,$@),-DTEST_ANDROID) \
	  -o $@ $< $(filter-out jabber-omemo-core.c,$(SRCS)) $(CRYPTO_FLAGS) $(LDLIBS)

check-random: $(RANDOM_TESTS)
	@set -e; for test in $(RANDOM_TESTS); do ./$$test; done

check: $(TEST_TARGET) check-random
	./$(TEST_TARGET) encrypt
	./$(TEST_TARGET) store

.PHONY: check check-random

clean:
	rm -f $(TARGET) $(INSTALL_DIR)/$(TARGET) $(TEST_TARGET) $(CBC_TEST_OBJECT) $(RANDOM_TESTS) $(CRYPTO_STAMP)

.PHONY: all clean
