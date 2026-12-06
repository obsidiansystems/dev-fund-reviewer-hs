{
  description = "Milestone Review Bot for the Canton Development Fund";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/e713fda5ec9fad59317d86214b1ee646a11896ea";

  outputs = { self, nixpkgs }:
    let
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};
      inherit (pkgs) lib;
      haskellPackages = pkgs.haskellPackages;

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

      # Programs the bot runs: tar unpacks a delivered repository's archive.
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
      }) (haskellPackages.callCabal2nix "dev-fund-reviewer" src { });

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
            fileset = lib.fileset.unions [ ./dev-fund-reviewer.cabal ./fourmolu.yaml ./.hlint.yaml ./src ./app ./test ];
          };
        } ''
        cd $src
        fourmolu --mode check src app test
        hlint src app test
        touch $out
      '';
    in
    {
      # dfreview, dfreview-write and dfreview-host. The build runs the tests.
      packages.${system}.default = dfreview;

      checks.${system} = {
        default = dfreview;
        inherit lint;
      };

      devShells.${system}.default = haskellPackages.shellFor {
        packages = _: [ dfreview ];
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
