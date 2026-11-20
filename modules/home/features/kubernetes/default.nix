{flakeLib, ...}:
flakeLib.mkFeature "kubernetes" {
  homeManager = {
    lib,
    pkgs,
    ...
  }: {
    home.packages = with pkgs;
      [
        fluxcd
        k3d
        kind
        # TODO(seh): Install this package again once it stops
        # vendoring a prebuilt "libwasmtime.a" archive, which Go now
        # rejects because it contains an LLVM bitcode section.
        #
        # See https://github.com/kptdev/kpt/issues/4866.
        #kpt
        kubernetes-helm
        kustomize
      ]
      # NB: On Darwin, the "kubectl" program is provided by OrbStack.
      ++ lib.optionals (!pkgs.stdenv.hostPlatform.isDarwin) [
        kubectl
      ];

    programs.k9s = {
      enable = true;
      # TODO(seh): Configure settings.
    };
  };
}
