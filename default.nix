let
  # This commit is from the nixos-26.05 branch. To update it, change both the
  # commit and the hash.
  nixpkgs = builtins.fetchTarball {
    url = "https://github.com/NixOS/nixpkgs/archive/404a3a3e461a61a380b1aea9655c4bf1012e4b01.tar.gz";
    sha256 = "1p6dz53i08qzrixnqvssrwl159d0pn5qkwi91nkvxd915vjnj92y";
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
