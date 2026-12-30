{
  description = "Test environment images of the Milestone Review Bot: dfreview-run and dfreview-proxy";

  # nixos-26.05 as of 2026-10-26; flake.lock adds its hash. `dfreview-host setup images` builds
  # both images and loads them into Docker.
  inputs.nixpkgs.url = "github:NixOS/nixpkgs/718f670e845328e9c2cecdd832835712b2cbd065";

  outputs = { self, nixpkgs }:
    let
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};
      inherit (pkgs) lib dockerTools;

      # The dpm of the image, newer than the one in the SDK: from 1.1 on it fetches a DAR that a
      # daml.yaml names in another git repository.
      dpm = pkgs.fetchurl {
        url = "https://github.com/digital-asset/dpm/releases/download/1.1.5/dpm-1.1.5-linux-amd64.tar.gz";
        hash = "sha256-aKmFpJ0FYpLFjkHDf8acGsnkQvg7tr104DuTOIoXRH8=";
      };

      # A Daml SDK bootstrapped at build time, as digital-asset/cn-quickstart nix/dpm.nix does it.
      # DA's files stay unchanged (no patchelf); nix-ld lets their prebuilt binaries start.
      damlSdk = { version, hash }: pkgs.stdenvNoCC.mkDerivation {
        pname = "dpm-sdk";
        inherit version;
        src = pkgs.fetchurl {
          name = "dpm-sdk-${version}-linux-amd64.tar.gz";
          url = "https://get.digitalasset.com/install/dpm-sdk/dpm-${version}-linux-amd64.tar.gz";
          inherit hash;
        };
        dontUnpack = true;
        dontFixup = true;
        installPhase = ''
          mkdir -p $out
          tar --strip-components=1 --no-same-owner -C $out -xzf $src
          chmod -R u+w $out
          DPM_HOME=$out $out/bin/dpm bootstrap $out
          # bin/dpm points into the embedded registry, which bootstrap no longer needs
          rm $out/bin/dpm
          tar --no-same-owner -C $out/bin -xzf ${dpm} dpm
          chmod 0555 $out/bin/dpm
          # damlc looks for the script service next to itself (cn-quickstart does the same)
          for d in $out/cache/components/damlc/*/damlc-dist-dpm; do
            jar=$(ls $out/cache/components/daml-script/*/script-service.jar 2>/dev/null | head -n 1)
            if [ -n "$jar" ]; then mkdir -p $d/lib/resources && ln -sf $jar $d/lib/resources/script-service.jar; fi
          done
          rm -rf $out/oci-registry $out/cache/oci-layout/*
        '';
      };

      # one SDK is baked in; other versions are installed by `dpm install` in phase 1, through the proxy
      sdks = {
        "3.6.3" = damlSdk { version = "3.6.3"; hash = "sha256-zaTyBs57TigcHWlW7mPxDNMdIuAljh6kKuMbxoQfKlQ="; };
      };

      # The licensing package of cn-quickstart, Canton's example application, whose contracts the tests
      # of an SDK create. provision.sh uploads it to a LocalNet. cn-quickstart publishes no DAR of it, so
      # it is built here, with the image's own SDK whatever version its daml.yaml names.
      cnQuickstart = pkgs.fetchFromGitHub {
        owner = "digital-asset";
        repo = "cn-quickstart";
        rev = "b190110257a229478fae18781f258073baeca157";
        hash = "sha256-uAHDc88zEueHozFlmGQVgKCiEuMV2ou38a3kWFLYBTA=";
      };
      licensingDar = let sdk = sdks."3.6.3"; in pkgs.runCommand "dfr-licensing-dar" { } ''
        cp -r ${cnQuickstart}/quickstart/daml daml
        chmod -R u+w daml
        cd daml/licensing
        sed -i 's/^sdk-version: .*/sdk-version: ${sdk.version}/' daml.yaml
        HOME=$TMPDIR DPM_HOME=${sdk} ${sdk}/bin/dpm build
        install -D .daml/dist/quickstart-licensing-0.0.1.dar $out/opt/dars/quickstart-licensing.dar
      '';

      # nixpkgs' coreutils is one program that acts by the name it is started under, so a test that
      # starts `true` as `docker` fails. coreutils-prefixed has a program for each tool, with a g in
      # front of its name, and comes from cache.nixos.org. An override of our own would be compiled.
      separateCoreutils = pkgs.runCommand "dfr-coreutils" { } ''
        mkdir -p $out/bin
        for tool in ${pkgs.coreutils-prefixed}/bin/g*; do
          ln -s "$tool" "$out/bin/''${tool##*/g}"
        done
      '';

      py = p: p.withPackages (ps: [ ps.pip ps.setuptools ps.wheel ]);

      # Node 25 and later come without corepack, so Node 26 gets that of Node 24, which it then runs itself.
      node26 = pkgs.symlinkJoin {
        name = "dfr-node26";
        paths = [
          pkgs.nodejs_26
          (pkgs.runCommand "dfr-corepack26" { } ''
            cp -r ${pkgs.nodejs-slim_24.corepack} $out
            chmod -R u+w $out
            sed -i '1s|^#!.*|#!${pkgs.nodejs-slim_26}/bin/node|' $out/lib/node_modules/corepack/dist/*.js
          '')
        ];
      };

      # Alternate toolchains. The planner puts /opt/toolchains/<name>/bin first on PATH.
      toolchains = pkgs.runCommand "dfr-toolchains" { } (''
        mkdir -p $out/opt/toolchains $out/opt/dpm
        ln -s ${pkgs.nodejs_22} $out/opt/toolchains/node22
        ln -s ${pkgs.nodejs_24} $out/opt/toolchains/node24
        ln -s ${node26} $out/opt/toolchains/node26
        ln -s ${pkgs.yarn} $out/opt/toolchains/yarn1
        ln -s ${pkgs.yarn-berry_4} $out/opt/toolchains/yarn4
        ln -s ${pkgs.rustup} $out/opt/toolchains/rustup
        ln -s ${py pkgs.python312} $out/opt/toolchains/python312
        ln -s ${py pkgs.python313} $out/opt/toolchains/python313
        ln -s ${pkgs.go_1_25} $out/opt/toolchains/go125
        ln -s ${pkgs.go_1_26} $out/opt/toolchains/go126
        ln -s ${pkgs.jdk17_headless.home} $out/opt/toolchains/jdk17
        ln -s ${pkgs.jdk21.home} $out/opt/toolchains/jdk21
        ln -s ${pkgs.jdk25_headless.home} $out/opt/toolchains/jdk25
        ln -s ${pkgs.gradle_8} $out/opt/toolchains/gradle8
        ln -s ${pkgs.gradle_9} $out/opt/toolchains/gradle9
      '' + lib.concatStrings (lib.mapAttrsToList (v: sdk: "ln -s ${sdk} $out/opt/dpm/${v}\n") sdks));

      user = dockerTools.fakeNss.override {
        extraPasswdLines = [ "dfr:x:1000:1000:dfreview run:/w/home:/bin/sh" ];
        extraGroupLines = [ "dfr:x:1000:" ];
      };

      # libraries for prebuilt binaries started through nix-ld (DA's components, downloaded tools)
      ldLibs = with pkgs; [ stdenv.cc.cc.lib zlib openssl gmp ncurses libffi ];
      ca = "/etc/ssl/certs/ca-bundle.crt";

      runImage = dockerTools.streamLayeredImage {
        name = "dfreview-run";
        maxLayers = 120;
        contents = with pkgs; [
          user dockerTools.caCertificates dockerTools.usrBinEnv dockerTools.binSh toolchains licensingDar
          bashInteractive separateCoreutils findutils gnugrep gnused gawk diffutils gnutar gzip xz zstd unzip zip which file procps
          git curl jq socat tini cacert gcc gnumake pkg-config cmake protobuf openssl.dev zlib.dev
          nodejs_22 corepack_22 (py python313) uv poetry cargo rustc clippy rustfmt go_1_26 jdk21 maven gradle_9 sbt ghc cabal-install nix-ld
        ];
        extraCommands = ''
          mkdir -p lib64 tmp w
          chmod 1777 tmp
          ln -s ${pkgs.nix-ld}/libexec/nix-ld lib64/ld-linux-x86-64.so.2
        '';
        config = {
          User = "1000:1000";
          WorkingDir = "/w";
          Entrypoint = [ "${pkgs.tini}/bin/tini" "--" ];
          Env = [
            # the JDK's bin is a symlink in nixpkgs, so it does not merge into /bin
            "PATH=/bin:/opt/toolchains/jdk21/bin"
            "HOME=/w/home"
            "LANG=C.UTF-8"
            "SSL_CERT_FILE=${ca}" "NIX_SSL_CERT_FILE=${ca}" "CURL_CA_BUNDLE=${ca}" "GIT_SSL_CAINFO=${ca}"
            "CARGO_HTTP_CAINFO=${ca}" "PIP_CERT=${ca}" "REQUESTS_CA_BUNDLE=${ca}"
            "JAVA_HOME=/opt/toolchains/jdk21"
            "JDK17=/opt/toolchains/jdk17" "JDK21=/opt/toolchains/jdk21" "JDK25=/opt/toolchains/jdk25"
            "PKG_CONFIG_PATH=${pkgs.openssl.dev}/lib/pkgconfig:${pkgs.zlib.dev}/share/pkgconfig"
            "PROTOC=${pkgs.protobuf}/bin/protoc"
            "NIX_LD=${pkgs.stdenv.cc.bintools.dynamicLinker}"
            "NIX_LD_LIBRARY_PATH=${lib.makeLibraryPath ldLibs}"
          ];
          Labels = {
            "org.opencontainers.image.title" = "dfreview-run";
            "org.opencontainers.image.description" = "Run image of the Milestone Review Bot test environment";
          };
        };
      };

      proxyImage = dockerTools.streamLayeredImage {
        name = "dfreview-proxy";
        contents = [ pkgs.squid dockerTools.fakeNss dockerTools.caCertificates ];
        extraCommands = ''
          mkdir -p tmp var/log/squid etc/dfreview/squid
          chmod 1777 tmp
        '';
        config = {
          User = "65534:65534";
          Entrypoint = [ "${pkgs.squid}/bin/squid" "-N" "-d" "1" "-f" "/etc/dfreview/squid/squid.conf" ];
          Labels = {
            "org.opencontainers.image.title" = "dfreview-proxy";
            "org.opencontainers.image.description" = "Allowlisting HTTPS proxy of the Milestone Review Bot test environment";
          };
        };
      };
    in {
      packages.${system} = {
        inherit runImage proxyImage;
        daml-sdk-3_6_3 = sdks."3.6.3";
      };
    };
}
