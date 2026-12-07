{flakeLib, ...}:
flakeLib.mkFeature "model-agent/opencode" {
  homeManager = {
    config,
    lib,
    pkgs,
    ...
  }: {
    programs.opencode = {
      cli = {
        scroll = {
          acceleration = true;
        };
      };
      enable = lib.mkDefault true;
      mutableSettings = lib.mkDefault true;
      package = lib.mkDefault pkgs.opencode;
      settings = {
        autoupdate = false;
        default_agent = "plan";
        formatter = {
          alejandra = {
            command = [
              (lib.getExe pkgs.alejandra)
              "--quiet"
              "$FILE"
            ];
            extensions = [".nix"];
          };
          cue = flakeLib.onlyWhen config ["lang/cue/tools"] {
            command = [
              (lib.getExe config.dotfiles.lang.cue.tools.formatFileProgram)
              "$FILE"
            ];
            extensions = [".cue"];
          };
          gofumpt = {
            command = [
              (lib.getExe pkgs.gofumpt)
              "$FILE"
            ];
            extensions = [".go"];
          };
          zig = {
            command = [
              (lib.getExe pkgs.zig)
              "fmt"
              "$FILE"
            ];
            extensions = [
              ".zig"
              ".zon"
            ];
          };
        };
      };
      skills = lib.genAttrs [
        "catch-up-on-recent-jj-changes"
        "close-bazel-drift"
      ] (name: ./skills/${name});
    };
  };
}
