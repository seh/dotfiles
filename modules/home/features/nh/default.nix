{flakeLib, ...}:
flakeLib.mkFeature "nh" {
  homeManager = {
    lib,
    pkgs,
    ...
  }: {
    programs.nh =
      {
        enable = lib.mkDefault true;
        package = lib.mkDefault pkgs.nh;
        clean = {
          enable = lib.mkDefault true;
          extraArgs = "--optimise";
        };
      }
      // (
        let
          hostName = "local";
          inherit (pkgs.stdenv.hostPlatform) isDarwin isLinux;
        in {
          # Set a default configuration only for the "nh" subcommand
          # that builds for this host's operating system: "nh darwin"
          # on macOS, and "nh os" on Linux.
          darwinFlake = lib.mkIf isDarwin (lib.mkDefault (".#darwinConfigurations." + hostName));
          # NB: We don't distinguish NixOS here from other Linux-based
          # operating system distributions.
          osFlake = lib.mkIf isLinux (lib.mkDefault (".#nixosConfigurations." + hostName));
        }
      );
  };
}
