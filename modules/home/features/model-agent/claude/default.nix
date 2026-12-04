{flakeLib, ...}:
flakeLib.mkFeature "model-agent/claude" {
  unfreePackages = ["claude-code"];

  homeManager = {
    config,
    lib,
    pkgs,
    ...
  }: let
    format-shell-program = pkgs.writeShellApplication {
      name = "format-shell-program";
      runtimeInputs = with pkgs; [
        coreutils
        file
        jq
        shfmt
      ];
      text = builtins.readFile ./format-shell-program;
    };

    enabledPluginIDs =
      lib.optional (config.dotfiles._resolved.inEffect "cloud/fly") "fly@sprites"
      ++ lib.optional (config.dotfiles._resolved.inEffect "lang/go/ls") "gopls-lsp@claude-plugins-official"
      ++ lib.optional (config.dotfiles._resolved.inEffect "lang/javascript/ls") "typescript-lsp@claude-plugins-official"
      ++ lib.optional (config.dotfiles._resolved.inEffect "lang/rust/tools") "rust-analyzer-lsp@claude-plugins-official";
  in {
    programs.claude-code = {
      enable = lib.mkDefault true;
      package = lib.mkDefault pkgs.claude-code;
      lspServers = lib.mkMerge [
        # NB: We configure Lua via "lspServers" rather than enabling
        # "lua-lsp@claude-plugins-official" because that marketplace
        # plugin invokes "lua-language-server" (the LuaLS project),
        # while our "lang/lua/ls" feature installs "emmylua-ls"
        # instead.
        (flakeLib.onlyWhen config ["lang/lua/ls"] {
          lua = {
            command = lib.getExe pkgs.emmylua-ls;
            extensionToLanguage = {
              ".lua" = "lua";
            };
          };
        })
        (flakeLib.onlyWhen config ["cloud/terraform/ls"] {
          terraform = {
            command = lib.getExe pkgs.terraform-ls;
            args = ["serve"];
            extensionToLanguage = {
              ".tf" = "terraform";
              ".tfvars" = "terraform";
            };
          };
        })
        (flakeLib.onlyWhen config ["dev/bazel/ls"] {
          starlark = {
            command = lib.getExe pkgs.starpls;
            args = ["server"];
            extensionToLanguage = {
              ".bazel" = "starlark";
              ".bzl" = "starlark";
              ".star" = "starlark";
            };
          };
        })
        (flakeLib.onlyWhen config ["dev/language-servers/formats"] {
          json = {
            command = lib.getExe pkgs.vscode-json-languageserver;
            args = ["--stdio"];
            extensionToLanguage = {
              ".json" = "json";
              ".jsonc" = "jsonc";
            };
          };
          nix = {
            command = lib.getExe pkgs.nixd;
            extensionToLanguage = {
              ".nix" = "nix";
            };
          };
          toml = {
            command = lib.getExe pkgs.taplo;
            args = ["lsp" "stdio"];
            extensionToLanguage = {
              ".toml" = "toml";
            };
          };
          yaml = {
            command = lib.getExe pkgs.yaml-language-server;
            args = ["--stdio"];
            extensionToLanguage = {
              ".yaml" = "yaml";
              ".yml" = "yaml";
            };
          };
        })
        (flakeLib.onlyWhen config ["lang/jsonnet/ls"] {
          jsonnet = {
            command = lib.getExe pkgs.jsonnet-language-server;
            extensionToLanguage = {
              ".jsonnet" = "jsonnet";
              ".libsonnet" = "jsonnet";
            };
          };
        })
        (flakeLib.onlyWhen config ["lang/shell/ls"] {
          bash = {
            command = lib.getExe pkgs.bash-language-server;
            args = ["start"];
            extensionToLanguage = {
              ".bash" = "shellscript";
              ".sh" = "shellscript";
            };
          };
        })
      ];
      marketplaces = flakeLib.onlyWhen config ["cloud/fly"] {
        # The attribute name must match the "name" field in the
        # marketplace's own manifest, which is how Claude Code
        # registers it.
        sprites = pkgs.fetchFromGitHub {
          owner = "superfly";
          repo = "sprites-claude-plugin";
          rev = "3804615b1881b871e106305f6599d9f8e608918d";
          hash = "sha256-bllGGElnziUOK+IFLdT1K/4lMzBztxo0jtX3WAYTtKk=";
        };
      };
      mutableSettings = true;
      settings =
        {
          # Write no attribution text of any kind into commit messages
          # or GitHub pull request descriptions: neither the
          # co-authorship byline nor the "Claude-Session" URL trailer.
          attribution = {
            commit = "";
            pr = "";
            sessionUrl = false;
          };
          model = "claude-opus-5";
          hooks = {
            PostToolUse = let
              jq = lib.getExe pkgs.jq;
              editingEvents = [
                "Edit"
                "Write"
              ];
              receiveInputFilePath = ''"$(${jq} --raw-output '.tool_input.file_path')"'';
              languages =
                lib.optional (config.dotfiles._resolved.inEffect "dev/bazel") {
                  # Bazel files
                  patterns = [
                    "*.bazel"
                    "*.bzl"
                  ];
                  command = ''${lib.getExe' pkgs.buildifier "buildifier"} ${receiveInputFilePath}'';
                }
                ++ lib.optional (config.dotfiles._resolved.inEffect "lang/cue/tools") {
                  # CUE files
                  patterns = ["*.cue"];
                  # Run the "cue" tool from the file's own directory,
                  # so that it finds the module dominating the file
                  # and parses it at the language version that
                  # containing module declares.
                  command = ''file=${receiveInputFilePath} && ${lib.getExe pkgs.cue} --chdir "$(${lib.getExe' pkgs.coreutils "dirname"} -- "''${file}")" fmt -- "''${file}"'';
                }
                ++ lib.optional (config.dotfiles._resolved.inEffect "lang/go/tools") {
                  # Go files
                  patterns = ["*.go"];
                  command = ''${lib.getExe pkgs.gofumpt} -w ${receiveInputFilePath}'';
                }
                ++ lib.optional (config.dotfiles._resolved.inEffect "lang/lua/tools") {
                  # Lua files
                  patterns = ["*.lua"];
                  command = ''${lib.getExe pkgs.stylua} --config-path ${config.dotfiles.lang.lua.tools.styluaConfigFile} -- ${receiveInputFilePath}'';
                }
                ++ lib.optional (config.dotfiles._resolved.inEffect "lang/markdown/tools") {
                  # Markdown files
                  patterns = ["*.md"];
                  # Specify the configuration file path explicitly, as
                  # "rumdl" finds candidate files on its own only by
                  # walking up through parent directories, and a
                  # hook's working directory need not sit beneath the
                  # home directory.
                  command = ''${lib.getExe pkgs.rumdl} fmt --config ${config.dotfiles.lang.markdown.tools.rumdlConfigFile} -- ${receiveInputFilePath}'';
                }
                ++ [
                  {
                    # Nix files
                    patterns = ["*.nix"];
                    command = ''${lib.getExe pkgs.alejandra} --quiet ${receiveInputFilePath}'';
                  }
                ]
                ++ lib.optional (config.dotfiles._resolved.inEffect "cloud/terraform") {
                  # Terraform files
                  patterns = [
                    "*.tf"
                    "*.tfvars"
                  ];
                  command = ''${lib.getExe' pkgs.tenv "terraform"} fmt ${receiveInputFilePath}'';
                }
                ++ lib.optional (config.dotfiles._resolved.inEffect "lang/zig/tools") {
                  # Zig files
                  patterns = [
                    "*.zig"
                    "*.zon"
                  ];
                  command = ''${lib.getExe pkgs.zig} fmt ${receiveInputFilePath}'';
                };
              mkEventHandlers = event:
                lib.concatMap (
                  lang:
                    map (pattern: {
                      type = "command";
                      "if" = "${event}(${pattern})";
                      inherit (lang) command;
                    })
                    lang.patterns
                )
                languages;
            in
              map (event: {
                matcher = event;
                hooks = mkEventHandlers event;
              })
              editingEvents
              ++ [
                {
                  # Potential shell programs
                  #
                  # The "format-shell-program" program decides
                  # internally whether to format the given file that
                  # changed, depending on whether it appears to be a
                  # shell program.
                  matcher = lib.concatStringsSep "|" editingEvents;
                  hooks = [
                    {
                      type = "command";
                      command = lib.getExe format-shell-program;
                    }
                  ];
                }
              ];
          };
          permissions = {
            defaultMode = "auto";
          };
          remoteControlAtStartup = true;
        }
        // lib.optionalAttrs (enabledPluginIDs != []) {
          enabledPlugins = lib.genAttrs enabledPluginIDs (_: true);
        };
    };
  };
}
