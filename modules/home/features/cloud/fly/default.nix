{flakeLib, ...}:
flakeLib.mkFeature "cloud/fly" {
  homeManager = {pkgs, ...}: {
    home.packages = with pkgs; [
      (flyctl.overrideAttrs (previous: let
        testPattern = "^TestVersionWithoutHostname$";
        isSkipFlag = lib.hasPrefix "-skip=";
        checkFlagsSkippingTest =
          if lib.any isSkipFlag previous.checkFlags
          then
            map (flag:
              if isSkipFlag flag
              then "${flag}|${testPattern}"
              else flag)
            previous.checkFlags
          else previous.checkFlags ++ ["-skip=${testPattern}"];
      in {
        # The "TestVersionWithoutHostname" test runs itself again under the "sandbox-exec" tool
        # with a profile that denies reading the hostname. When the build already runs within a
        # sandbox, as Nix's builds on macOS do, macOS may not permit applying that profile. Skip
        # the test only when a trial application of the same profile fails.
        preCheck =
          previous.preCheck
          + lib.optionalString stdenv.hostPlatform.isDarwin ''
            if ! /usr/bin/sandbox-exec \
                -p '(version 1)(allow default)(deny sysctl-read (sysctl-name "kern.hostname"))' \
                /usr/bin/true; then
              checkFlags=${lib.escapeShellArg (lib.concatStringsSep " " checkFlagsSkippingTest)}
            fi
          '';
      }))
    ];
  };
}
