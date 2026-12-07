{flakeLib, ...}:
# The CUE toolchain, active when this configuration expresses the
# "lang/cue" interest: the "cue" program, and a program that formats
# one CUE file with it.
flakeLib.mkFeature "lang/cue/tools" {
  preconditions = ["lang/cue"];
  homeManager = {
    options = {
      lib,
      pkgs,
      ...
    }: {
      options.dotfiles.lang.cue.tools.formatFileProgram = lib.mkOption {
        type = lib.types.package;
        default = pkgs.writeShellApplication {
          name = "format-cue-file";
          runtimeInputs = with pkgs; [
            coreutils
            cue
          ];
          # Run the "cue" tool from the file's own directory, so that
          # it finds the module dominating the file and parses it at
          # the language version that containing module declares.
          text = ''
            file="''${1}"
            cue --chdir "$(dirname -- "''${file}")" fmt -- "''${file}"
          '';
        };
        description = ''
          Program that formats the one CUE file whose path it receives
          as its sole argument.
        '';
      };
    };
    config = {pkgs, ...}: {
      home.packages = with pkgs; [
        cue
      ];
    };
  };
}
