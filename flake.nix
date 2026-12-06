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
          # One derivation per note, from the note and its context alone, so Nix
          # reuses every page whose note and context are unchanged.
          notePage = file:
            let name = lib.removeSuffix ".org" file;
            in pkgs.stdenv.mkDerivation {
              name = "page-${lib.strings.sanitizeDerivationName name}";
              dontUnpack = true;
              buildInputs = [ self'.packages.buildEmacs ];
              note = builtins.path {
                path = self.publishSrc + "/public/${file}";
                name = "note.org";
              };
              # read at eval time, so the page depends on this note's context, not the whole index
              context = builtins.toFile "context.el"
                (builtins.unsafeDiscardStringContext
                  (builtins.readFile "${self'.packages.notebook-index}/contexts/${name}.el"));
              buildPhase = ''
                mkdir -p notebook/public
                cd notebook
                cp $note public/${lib.escapeShellArg file}
                export ORGDIR=$PWD REVIEW_MODE=page REVIEW_CONTEXT=$context
                export PUBLISH_URL=${self.publishUrl}
                emacs --load ${./publish-review.el} --batch \
                  --eval ${lib.escapeShellArg ''(publish-review-page "public/${file}")''}
              '';
              installPhase = ''
                mkdir -p $out
                cp out/*.html $out/
              '';
            };
          # what org-publish-get-base-files finds for html-export
          noteFiles = builtins.attrNames (lib.filterAttrs
            (file: type: type == "regular" && builtins.match "[^.].*[.]org" file != null)
            (builtins.readDir (self.publishSrc + "/public")));
          pages = lib.genAttrs noteFiles notePage;
          publicNotes = lib.filterAttrs
            (file: type: type == "regular" && builtins.match "[A-Za-z0-9._+-]+[.]org" file != null)
            (builtins.readDir (self.publishSrc + "/public"));
        in {
          legacyPackages.pages = pages;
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
              ${pkgs.rsync}/bin/rsync --verbose --recursive --copy-links ${self'.packages.site}/ ./
              chown -R  $USER:users .
              git status
              git config user.email "flake-deploy@localhost"
              git config user.name "flake-deploy"
              git add .
              git commit -m "flake build"
              git push
              set +x
            '';
            # Contexts for the pages, and every part of the site that isn't a note.
            notebook-index = pkgs.stdenv.mkDerivation {
              name = "notebook-index";
              src = self.publishSrc;
              buildInputs = [ self'.packages.buildEmacs ];
              buildPhase = ''
                mkdir ./out
                export ORGDIR=$PWD REVIEW_MODE=index
                export PUBLISH_URL=${self.publishUrl}
                emacs --load ${
                  ./publish-review.el
                } --batch --eval '(progn (write-note-contexts "contexts") (publish-review-furniture))'
              '';
              installPhase = ''
                mkdir -p $out/furniture
                cp -R contexts $out/contexts
                cp -R out/*.{html,xml} out/static $out/furniture/
              '';
            };

            site = pkgs.symlinkJoin {
              name = "site";
              paths = [ "${self'.packages.notebook-index}/furniture" ]
                ++ lib.attrValues pages;
            };

            # The whole site in one go, without the index; for checking site against.
            site-full = pkgs.stdenv.mkDerivation {
              name = "site-full";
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
