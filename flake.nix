{
  description = "XMPP client for Emacs";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
  # Immutable 23.11 release: the exact declared minimum, not the final 29.x.
  inputs.nixpkgs-emacs291.url = "github:NixOS/nixpkgs/057f9aecfb71c4437d2b27d3323df7f93c010b7e";
  inputs.keymap-popup = {
    url = "git+https://git.thanosapollo.org/emacs-keymap-popup.git";
    flake = false;
  };

  outputs = { self, nixpkgs, nixpkgs-emacs291, keymap-popup }:
    let
      systems = [
        # Note: Most of the testing I've done is x86_64-linux and
        # aarch64-linux.  If you find any issues with darwin feel free
        # to report/submit a PR.
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];

      forAllSystems = nixpkgs.lib.genAttrs systems;

      keymapPopupVersion = "0.4.2";

      # Build everything for one concrete Emacs.  Called once per
      # variant (full build, and emacs-nox) so the test matrix can
      # exercise both.
      mkVariant = pkgs: emacs:
        let
          lib = pkgs.lib;
          emacsPackages = pkgs.emacsPackagesFor emacs;

          source = lib.fileset.toSource {
            root = ./.;
            fileset = lib.fileset.unions [
              ./Makefile
              ./admin
              ./lisp
              ./src
              ./tests
            ];
          };

          keymapPopup = emacsPackages.trivialBuild {
            pname = "keymap-popup";
            version = keymapPopupVersion;
            src = keymap-popup;
            packageRequires = [ ];
          };

          emacsWithPackages = emacsPackages.emacsWithPackages (epkgs: [
            epkgs.fsm
            keymapPopup
            epkgs.package-lint
            epkgs.relint
          ]);

          moduleCFlags = "-I${emacs}/include -fPIC -Wall -Wno-pointer-sign -Wno-unused-function -I.";

          mkOmemoModule = { pname, crypto, buildInputs }: pkgs.stdenv.mkDerivation {
            inherit pname buildInputs;
            version = "git";
            src = source;
            nativeBuildInputs = [ pkgs.gnumake pkgs.pkg-config ];
            dontConfigure = true;

            buildPhase = ''
              runHook preBuild
              mkdir -p out
              CFLAGS="${moduleCFlags}" make -C src CRYPTO=${crypto} INSTALL_DIR="$PWD/out"
              runHook postBuild
            '';

            installPhase = ''
              runHook preInstall
              mkdir -p $out/lib/emacs-jabber
              cp out/jabber-omemo-core.* $out/lib/emacs-jabber/
              runHook postInstall
            '';
          };

          omemoModule = mkOmemoModule {
            pname = "emacs-jabber-omemo-module";
            crypto = "mbedtls";
            buildInputs = [ pkgs.mbedtls ];
          };

          omemoModuleOpenssl = mkOmemoModule {
            pname = "emacs-jabber-omemo-module-openssl";
            crypto = "openssl";
            buildInputs = [ pkgs.openssl ];
          };

          # Recursive Make and the matrix runner use their own job variables.
          testJobBudget = ''
            jobs="''${NIX_BUILD_CORES:-1}"
            case "$jobs" in *[!0-9]*) jobs=1 ;; esac
            if ! [ "$jobs" -gt 0 ] 2>/dev/null; then
              jobs=1
            fi
          '';

          # Run a Makefile test target in a sandbox that mirrors a
          # buildd: clean HOME/XDG, the module built from source.
          mkTests = { pname, target, cryptoBuildInputs ? [ pkgs.mbedtls ], extraMakeFlags ? "" }: pkgs.stdenv.mkDerivation {
            inherit pname;
            version = "git";
            src = source;
            nativeBuildInputs = [ emacsWithPackages pkgs.gnumake pkgs.pkg-config pkgs.gnupg ];
            buildInputs = cryptoBuildInputs;
            dontConfigure = true;

            buildPhase = ''
              runHook preBuild
              export HOME="$TMPDIR/home"
              export XDG_CACHE_HOME="$TMPDIR/cache"
              export XDG_CONFIG_HOME="$TMPDIR/config"
              export XDG_DATA_HOME="$TMPDIR/share"
              export XDG_STATE_HOME="$TMPDIR/state"
              mkdir -p "$HOME" "$XDG_CACHE_HOME" "$XDG_CONFIG_HOME" \
                "$XDG_DATA_HOME" "$XDG_STATE_HOME"
              ${testJobBudget}
              CFLAGS="${moduleCFlags}" \
                EMACS_CMD=emacs \
                JABBER_ENV_WRAPPED=1 \
                make ${target} ${extraMakeFlags} JOBS="$jobs"
              runHook postBuild
            '';

            installPhase = ''
              runHook preInstall
              mkdir -p $out
              touch $out/tests-passed
              if [ -d .test-results ]; then
                cp -r .test-results $out/test-results
              fi
              runHook postInstall
            '';
          };
        in {
          inherit emacs emacsWithPackages keymapPopup omemoModule omemoModuleOpenssl source;
          compiler = mkTests { pname = "emacs-jabber-compiler"; target = "do-lint-byte-comp do-lint-native-comp lint-package-lint"; };
          nativeCheck = mkTests {
            pname = "emacs-jabber-native-check";
            target = "do-native-check";
          };
          nativeCheckOpenssl = mkTests {
            pname = "emacs-jabber-native-check-openssl";
            target = "do-native-check";
            cryptoBuildInputs = [ pkgs.openssl ];
            extraMakeFlags = "CRYPTO=openssl";
          };
          # Per-file: one Emacs per test file (fast, good isolation).
          tests = mkTests { pname = "emacs-jabber-tests"; target = "test"; };
          testsOpenssl = mkTests {
            pname = "emacs-jabber-tests-openssl";
            target = "test";
            cryptoBuildInputs = [ pkgs.openssl ];
            extraMakeFlags = ''CRYPTO=openssl TESTS="tests/jabber-test-omemo-admission.el tests/jabber-test-omemo-message.el tests/jabber-test-omemo-module.el tests/jabber-test-omemo-own-list.el tests/jabber-test-omemo-protocol.el tests/jabber-test-omemo-store.el tests/jabber-test-omemo-trust.el tests/jabber-test-chat.el tests/jabber-test-httpupload.el"'';
          };
          # Combined: every file in one Emacs, suite run twice -- mirrors
          # dh_elpa_test and catches cross-test state pollution.
          testsOneshot = mkTests { pname = "emacs-jabber-tests-oneshot"; target = "test-oneshot"; };
        };

      mkJabber = system:
        let
          pkgs = import nixpkgs { inherit system; };
          pkgs291 = import nixpkgs-emacs291 { inherit system; };
        in {
          inherit pkgs;
          full = mkVariant pkgs pkgs.emacs;
          minimum = mkVariant pkgs pkgs291.emacs29-nox;
          # emacs-nox has no image support and does not preload many
          # libraries (e.g. `image'); this is what Debian ships, so it
          # catches build-only-on-nox bugs the full build hides.
          nox = mkVariant pkgs pkgs.emacs-nox;
        };
    in {
      packages = forAllSystems (system:
        let jabber = mkJabber system;
        in {
          default = jabber.full.omemoModule;
          keymap-popup = jabber.full.keymapPopup;
          omemo-module = jabber.full.omemoModule;
        });

      checks = forAllSystems (system:
        let jabber = mkJabber system;
        in {
          omemo-module = jabber.full.omemoModule;
          omemo-module-openssl = jabber.full.omemoModuleOpenssl;
          native-check = jabber.full.nativeCheck;
          native-check-openssl = jabber.full.nativeCheckOpenssl;
          compiler = jabber.full.compiler;
          # Test matrix: {full, nox, 29.1, openssl} x {per-file, combined-twice}.
          test = jabber.full.tests;
          test-nox = jabber.nox.tests;
          test-minimum = jabber.minimum.tests;
          test-omemo-openssl = jabber.full.testsOpenssl;
          test-oneshot = jabber.full.testsOneshot;
          test-oneshot-nox = jabber.nox.testsOneshot;
        });

      devShells = forAllSystems (system:
        let jabber = mkJabber system;
        in {
          default = jabber.pkgs.mkShell {
            packages = with jabber.pkgs; [
              cacert
              gcc
              git
              gnumake
              gnupg
              jabber.full.emacsWithPackages
              mbedtls
              openssl
              pkg-config
            ];

            shellHook = ''
              export EMACS_CMD=emacs
              export CFLAGS="-I${jabber.full.emacs}/include''${CFLAGS:+ $CFLAGS}"
              # The module is loaded by Emacs outside this shell, after
              # its store paths may have been garbage-collected.
              export MBED_STATIC=1
            '';
          };
        });
    };
}
