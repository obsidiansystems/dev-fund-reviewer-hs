{
  description = "Milestone Review Bot for the Canton Development Fund";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/e713fda5ec9fad59317d86214b1ee646a11896ea";

  outputs = { self, nixpkgs }:
    let
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};
      haskellPackages = pkgs.haskellPackages;
      dfreview = haskellPackages.callCabal2nix "dev-fund-reviewer" ./. { };
    in
    {
      packages.${system}.default = dfreview;

      devShells.${system}.default = haskellPackages.shellFor {
        packages = _: [ dfreview ];
        nativeBuildInputs = [
          pkgs.cabal-install
          pkgs.git
        ];
      };
    };
}
