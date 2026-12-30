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
  # Signet doesn't support crypton 1.1 yet, but Hoogle's dependencies need it. So
  # use an older crypton for Signet and get Hoogle from the normal package set.
  # Both of these can be removed once Signet supports crypton 1.1.
  source-overrides = {
    crypton = "1.0.6";
  };
  overrides = _: _: { inherit (pkgs.haskellPackages) hoogle; };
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
