{
  description = "Reproducible Valet Android build environment";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs = { self, nixpkgs }:
    let
      systems = [ "x86_64-linux" ];

      # androidenv needs the Android SDK licence accepted, and the build-tools
      # come straight from Google, so they are unfree.
      pkgsFor = system: import nixpkgs {
        inherit system;
        config = {
          allowUnfree = true;
          android_sdk.accept_license = true;
        };
      };

      forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f (pkgsFor system));

      buildToolsVersion = "36.0.0";

      androidCompositionFor = pkgs: pkgs.androidenv.composeAndroidPackages {
        buildToolsVersions = [ buildToolsVersion ];
        platformVersions = [ "37.1" ];
        includeEmulator = false;
        includeSystemImages = false;
        includeNDK = false;
        includeSources = false;
      };

      toolsFor = pkgs:
        let
          androidComposition = androidCompositionFor pkgs;

          buildTools = builtins.head androidComposition.build-tools;

          # build-tools installs under libexec/, nothing lands on $PATH,
          # so expose just the dexdump binary.
          dexdump = pkgs.runCommandLocal "dexdump-${buildToolsVersion}" { } ''
            mkdir -p $out/bin
            ln -s ${buildTools}/libexec/android-sdk/build-tools/${buildToolsVersion}/dexdump \
              $out/bin/dexdump
          '';
        in
        [
          androidComposition.androidsdk
          pkgs.jdk11
          pkgs.aapt        # aapt/aapt2 (standalone, free build from AOSP)
          pkgs.apksigner   # sign / verify APKs
          # Pinned to Python 3.12: newer zipfile versions clear the UTF-8 flag that apksigner
          # sets on ZIP entries, so `apksigcopier compare` reports a CHUNKED_SHA256 digest
          # mismatch on APKs that are fine. release.yml pins 3.12 for the same reason.
          (pkgs.python312Packages.toPythonApplication pkgs.python312Packages.apksigcopier)
          dexdump          # from Android build-tools ${buildToolsVersion}
          pkgs.bat
          pkgs.dos2unix
          pkgs.unzip
          pkgs.diffoscope
        ];
    in
    {
      devShells = forAllSystems (pkgs:
        let
          androidSdk = (androidCompositionFor pkgs).androidsdk;
        in
        {
          default = pkgs.mkShellNoCC {
            packages = toolsFor pkgs;
            ANDROID_HOME = "${androidSdk}/libexec/android-sdk";
            ANDROID_SDK_ROOT = "${androidSdk}/libexec/android-sdk";
            JAVA_HOME = "${pkgs.jdk21}";
            JAVA11_ROOT = "${pkgs.jdk11}";
            GRADLE_OPTS = "-Dorg.gradle.project.android.aapt2FromMavenOverride=${pkgs.aapt}/bin/aapt2";

            shellHook = ''
              echo "android-sdk: API 37.1, build-tools 36.0.0"
              echo "java-toolchain: JDK 11 available for Scala"
              echo "apk-tools: aapt apksigner dexdump bat dos2unix unzip diffoscope"
            '';
          };
        });

      # `nix build` / `nix profile install .` gives the same set as a single env
      packages = forAllSystems (pkgs: {
        default = pkgs.buildEnv {
          name = "apk-tools";
          paths = toolsFor pkgs;
        };
      });

      formatter = forAllSystems (pkgs: pkgs.nixfmt);
    };
}
