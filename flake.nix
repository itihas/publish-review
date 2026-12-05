{
  nixConfig = {
    extra-substituters = [
      "https://cache.nixos.org"
      "https://nix-community.cachix.org"
    ];
    trusted-public-keys = [
      "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
      "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="
    ];
  };

  inputs.nixpkgs.url = "github:NixOS/nixpkgs";
  inputs.flake-parts.url = "github:hercules-ci/flake-parts";
  inputs.emacs-overlay.url = "github:nix-community/emacs-overlay";

  outputs = inputs@{ ... }: {
    flakeModules.default = { self, lib, ... }: {
      options.flake = with lib; {
        publishSrc = mkOption { type = types.path; };
        publishTarget = mkOption { type = types.str; };
        publishUrl = mkOption { type = types.str; };
        substackUrl = mkOption {
          type = types.nullOr types.str;
          default = null;
          description = "Publication that `nix run .#substack` makes drafts in; PUBLICATION_URL overrides it.";
        };
      };

      config = {
        systems = [ "x86_64-linux" ];
        perSystem = { self', inputs', pkgs, system, ... }:
        let
          # One Substack-flavoured markdown export per published note: nix build .#substack.<note>
          substackPost = name:
            pkgs.stdenv.mkDerivation {
              name = "substack-${name}";
              src = self.publishSrc;
              buildInputs = [ self'.packages.buildEmacs ];
              buildPhase = ''
                export ORGDIR=$PWD
                export PUBLISH_URL=${self.publishUrl}
                emacs --load ${
                  ./publish-review.el
                } --batch --eval '(export-substack-markdown "public/${name}.org" "out")'
              '';
              installPhase = "cp -R out $out";
            };
          publicNotes = lib.filterAttrs
            (file: type: type == "regular" && builtins.match "[A-Za-z0-9._+-]+[.]org" file != null)
            (builtins.readDir (self.publishSrc + "/public"));
        in {
          legacyPackages.substack = lib.mapAttrs'
            (file: _: let name = lib.removeSuffix ".org" file;
                      in lib.nameValuePair name (substackPost name))
            publicNotes;


          devShells.default = pkgs.mkShell {
            packages = [ self'.packages.buildEmacs ];
            shellHook = ''
              export ORGDIR=$PWD
              alias emacs="emacs --load ${./publish-review.el} --quick"
            '';
          };

          apps.default = {
            type = "app";
            program = self'.packages.push;
          };

          apps.substack = {
            type = "app";
            program = "${self'.packages.substack-draft}/bin/substack-draft";
          };

          packages = {
            buildEmacs =
              inputs.emacs-overlay.lib.${system}.emacsWithPackagesFromUsePackage {
                package =
                  inputs.emacs-overlay.packages.${system}.emacs-unstable-nox;
                config = ./publish-review.el;
              };

            default = self'.packages.site;

            python-substack = pkgs.python3Packages.buildPythonApplication {
              pname = "python-substack";
              version = "0.10.0";
              pyproject = true;
              src = pkgs.fetchFromGitHub {
                owner = "ma2za";
                repo = "python-substack";
                rev = "2a803960bcbbc0572efafb53dcb7e2ace7bfb404";
                hash = "sha256-LWu7b2OVhQDjz+bZcJrrIGfxBJq+6M13DkYU1hudgEg=";
              };
              build-system = [ pkgs.python3Packages.poetry-core ];
              dependencies = with pkgs.python3Packages; [
                requests
                python-dotenv
                pyyaml
                markdown-it-py
                mdit-py-plugins
              ];
            };

            # Builds .#substack.<note> for the given note in the flake at $FLAKE (default: .)
            # and makes a draft of it; publishing stays a click in Substack.
            substack-draft = pkgs.writeShellApplication {
              name = "substack-draft";
              runtimeInputs = [ self'.packages.python-substack ];
              text = ''
                note=$(basename "''${1:?usage: nix run .#substack -- public/<note>.org}" .org)
                export PUBLICATION_URL="''${PUBLICATION_URL:-${
                  if self.substackUrl == null then "" else self.substackUrl
                }}"
                : "''${PUBLICATION_URL:?set substackUrl in the flake or PUBLICATION_URL}"
                if [ -z "''${COOKIES_STRING:-}" ]; then
                  export COOKIES_PATH="''${COOKIES_PATH:-$HOME/.config/substack/cookies.json}"
                fi
                post=$(nix build --no-link --print-out-paths "''${FLAKE:-.}#substack.\"$note\"")
                cd "$post"
                substack drafts create post.md --title "$(cat title)" --subtitle "$(cat subtitle)" --slug "$(cat slug)"
                echo
                echo "Once it's published, add to the note's properties:"
                echo ":CROSSPOSTS: ''${PUBLICATION_URL%/}/p/$(cat slug)"
              '';
            };
            push = pkgs.writeShellScriptBin "push" ''
              set -x
              rm -rf /tmp/review
              git clone ${self.publishTarget} /tmp/review --depth=1
              cd /tmp/review
              ${pkgs.rsync}/bin/rsync --verbose --recursive ${self'.packages.site}/ ./
              chown -R  $USER:users .
              git status
              git config user.email "flake-deploy@localhost"
              git config user.name "flake-deploy"
              git add .
              git commit -m "flake build"
              git push
              set +x
            '';
            site = pkgs.stdenv.mkDerivation {
              name = "site";
              src = self.publishSrc;
              buildInputs = [ self'.packages.buildEmacs ];
              buildPhase = ''
                mkdir ./out
                export ORGDIR=$PWD
                export PUBLISH_URL=${self.publishUrl}
                emacs --load ${
                  ./publish-review.el
                } --batch --eval "(publish-itihas-review)"
              '';
              installPhase = ''
                mkdir -p $out
                cp -R out/*.{html,xml} $out/
                cp -R out/static $out/static
              '';
            };
          };
        };
      };
    };
  };
}
