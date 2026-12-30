let
  # This commit is from the nixos-26.11 branch. To update it, change both the
  # commit and the hash.
  nixpkgs = builtins.fetchTarball {
    url = "https://github.com/NixOS/nixpkgs/archive/2b3e32f383b898dd2d63f0133062d3f176925674.tar.gz";
    sha256 = "01vk6bbz23c360lflr50vjyx7j0phlmzid2h3jmp3l770wpxspq1";
  };
  pkgs = import nixpkgs {};
in
pkgs.haskellPackages.developPackage {
  root = ./.;
  modifier =
    drv:
    pkgs.haskell.lib.addBuildTools drv (
      with pkgs.haskellPackages;
      [
        cabal-install
        cabal-gild
        haskell-language-server
        hlint
        ormolu
      ]
    );
}
