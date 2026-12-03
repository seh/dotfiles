{flakeLib, ...}:
flakeLib.mkFeature "dev/hunk" {
  homeManager = {pkgs, ...}: {
    home.packages = with pkgs; [
      hunk
    ];
    xdg.configFile."hunk/config.toml".source = (pkgs.formats.toml {}).generate "hunk-config.toml" {
      # Home Manager links this file to a read-only copy in the Nix
      # store, so keep "hunk" from offering when quitting to save view
      # settings changed during the session into this file.
      prompt_save_view_preferences = false;
    };
  };
}
