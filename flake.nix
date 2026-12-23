{
  description = "Milestone Review Bot for the Canton Development Fund";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/e713fda5ec9fad59317d86214b1ee646a11896ea";

  outputs = { self, nixpkgs }:
    let
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};
      inherit (pkgs) lib;

      # A package without the extras that nothing uses: its HTML
      # documentation, where Haddock can hang when it runs on several threads,
      # and a second copy of each library module, compiled for profiling.
      withoutExtras = pkgs.haskell.lib.compose.overrideCabal (_: {
        doHaddock = false;
        enableLibraryProfiling = false;
      });

      # The writer and the modules it imports are a package of their own, in
      # writer/. The rest of the bot depends on it.
      haskellPackages = pkgs.haskellPackages.extend (final: _: {
        dev-fund-reviewer-writer = withoutExtras
          (final.callCabal2nix "dev-fund-reviewer-writer"
            (lib.fileset.toSource { root = ./writer; fileset = ./writer; })
            { });
      });

      # The folders the programs read at run time: the bot's instructions and
      # settings. The wrapper below points DFREVIEW_ROOT at a copy of them.
      instructions = [ "config" "criteria" "prompts" "knowledge" "sandbox" "eval" ];

      # Only what the build and the tests read, so that editing a document
      # does not rebuild the programs.
      src = lib.fileset.toSource {
        root = ./.;
        fileset = lib.fileset.unions ([
          ./dev-fund-reviewer.cabal
          ./LICENSE
          ./src
          ./app
          ./test
          ./fund
          ./docs/calibration.md
        ] ++ map (folder: ./. + "/${folder}") instructions);
      };

      # Programs the bot runs: on the test host, tar unpacks LocalNet's release.
      runtimePrograms = [ pkgs.gnutar pkgs.gzip ];

      dfreview = pkgs.haskell.lib.compose.overrideCabal (old: {
        buildTools = (old.buildTools or [ ]) ++ [ pkgs.makeWrapper ];
        testToolDepends = (old.testToolDepends or [ ]) ++ runtimePrograms;
        postInstall = (old.postInstall or "") + ''
          mkdir -p $out/share/dev-fund-reviewer
          cp -r ${lib.concatStringsSep " " instructions} $out/share/dev-fund-reviewer/
          for program in $out/bin/*; do
            wrapProgram "$program" \
              --set-default DFREVIEW_ROOT $out/share/dev-fund-reviewer \
              --prefix PATH : ${lib.makeBinPath runtimePrograms}
          done
        '';
      }) (withoutExtras (haskellPackages.callCabal2nix "dev-fund-reviewer" src { }));

      # The writer with the one folder of the bot's settings that it reads,
      # for config/board.json.
      writer = pkgs.runCommand "dfreview-write" { nativeBuildInputs = [ pkgs.makeWrapper ]; } ''
        mkdir -p $out/bin $out/share/dfreview-write
        cp -r ${./config} $out/share/dfreview-write/config
        makeWrapper ${haskellPackages.dev-fund-reviewer-writer}/bin/dfreview-write $out/bin/dfreview-write \
          --set-default DFREVIEW_ROOT $out/share/dfreview-write
      '';

      # Programs of one commit: each knows the commit it was built from, as
      # DFREVIEW_TOOL_COMMIT. The review names that commit, and the test
      # host takes only plans of its own commit. A tree with changes that
      # are not committed has no commit to name. This is a wrapper around
      # the build, so that a commit that changes no source builds nothing
      # again.
      atCommit = name: programs: pkgs.symlinkJoin {
        name = "${name}-${self.shortRev or "uncommitted"}";
        paths = programs;
        nativeBuildInputs = [ pkgs.makeWrapper ];
        postBuild = lib.optionalString (self ? rev) ''
          for program in $out/bin/*; do
            wrapProgram "$program" --set DFREVIEW_TOOL_COMMIT ${self.rev}
          done
        '';
      };

      # The formatter and the linter, at the versions the lint check uses.
      linters = [ haskellPackages.fourmolu haskellPackages.hlint ];

      # Formatting and hints: fails when a Haskell file is not formatted as
      # fourmolu.yaml says, or when hlint has a hint .hlint.yaml does not turn off.
      lint = pkgs.runCommand "dev-fund-reviewer-lint"
        {
          nativeBuildInputs = linters;
          src = lib.fileset.toSource {
            root = ./.;
            # fourmolu reads the language and extensions from the cabal file
            fileset = lib.fileset.unions [ ./dev-fund-reviewer.cabal ./fourmolu.yaml ./.hlint.yaml ./src ./app ./test ./writer ];
          };
        } ''
        cd $src
        fourmolu --mode check src app test writer
        hlint src app test writer
        touch $out
      '';
    in
    {
      packages.${system} = {
        # dfreview, dfreview-host and dfreview-write. The build runs the tests.
        default = atCommit "dev-fund-reviewer" [ dfreview writer ];

        # dfreview-write alone, which is all that the jobs with the GitHub
        # App's token build and run.
        writer = atCommit "dfreview-write" [ writer ];
      };

      checks.${system} = {
        default = dfreview;
        inherit lint;
      };

      apps.${system}.fix = {
        type = "app";
        program = "${pkgs.writeShellApplication {
          name = "fix";
          runtimeInputs = linters ++ [ haskellPackages.apply-refact ];
          text = ''
            fourmolu --mode inplace src app test writer
            find src app test writer -name "*.hs" -exec hlint --refactor --refactor-options=--inplace {} \;
          '';
        }}/bin/fix";
      };

      devShells.${system}.default = haskellPackages.shellFor {
        packages = p: [ dfreview p.dev-fund-reviewer-writer ];
        nativeBuildInputs = [
          pkgs.cabal-install
          haskellPackages.haskell-language-server
          pkgs.git
          # applies hlint's hints: hlint --refactor --refactor-options=--inplace FILE
          haskellPackages.apply-refact
        ] ++ linters ++ runtimePrograms;
      };
    };
}
