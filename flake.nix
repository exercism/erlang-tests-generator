{
  inputs.nixpkgs.url = "github:nixos/nixpkgs/nixos-26.11";
  inputs.flake-utils.url = "github:numtide/flake-utils";

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        version =
          if self ? shortRev
          then "${self.lastModifiedDate}-${self.shortRev}"
          else "${self.lastModifiedDate}-dirty";

        selfpkgs = self.outputs.packages.${system};

        pkgs = nixpkgs.legacyPackages.${system};
        erlang = pkgs.beam.interpreters.erlang_29.overrideAttrs (old: rec {
          version = "29.2";
          src = pkgs.fetchurl {
            url = "https://github.com/erlang/otp/releases/download/OTP-${version}/otp_src_${version}.tar.gz";
            hash = "sha256-tdKkDDUDwPLpMOaes0m1DN9qUtvLxWx+/IwJQt0n0LE=";
          };
          meta = old.meta // {
            changelog = "https://github.com/erlang/otp/releases/tag/OTP-${version}";
          };
        });
        beampkgs = pkgs.beam.packages.erlang_29.overrideScope (_: _: { inherit erlang; });
      in
      rec {
        defaultApp = {
          type = "app";
          program = "${selfpkgs.erlangTestGenerator}/bin/testgen";
        };

        packages.erlangTestGenerator = beampkgs.buildRebar3 rec {
          name = "erlang-test-generator";
          inherit version;

          src = self;

          checkouts = beampkgs.fetchRebar3Deps {
            name = "${name}-deps";
            inherit version;
            src = self;
            sha256 = "1xvg2xyiyiwqn1ylbhvd528jyvvsv0m51p7wgs9zfx7k4r6pxa7h";
          };

          buildInputs = [ ];

          preConfigure = ''
            cp --no-preserve=all -R ${checkouts}/_checkouts _checkouts
          '';

          buildPhase = ''
            HOME=. rebar3 escriptize
          '';

          installPhase = ''
            mkdir -p $out/bin
            install _build/default/bin/testgen $out/bin/testgen
          '';
        };

        devShell = pkgs.mkShell {
          buildInputs = [
            # build tools
            erlang
            beampkgs.rebar3
            pkgs.gnumake

            # nix helpers
            pkgs.nixpkgs-fmt
          ];
        };
      }
    );
}
