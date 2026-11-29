{
  description = "shen-cl — Nix-managed Common Lisp development environment";
  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
  outputs = { nixpkgs, ... }:
    let
      systems = [ "aarch64-darwin" "aarch64-linux" "x86_64-linux" ];
      each = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});
      # On aarch64-darwin, nixpkgs builds SBCL with the mark-region GC, whose
      # final compaction in save-lisp-and-die fails heap verification on this
      # build. Use the default generational GC there (built from source).
      sbcl = pkgs:
        if pkgs.stdenv.hostPlatform.system == "aarch64-darwin"
        then pkgs.sbcl.overrideAttrs (_: { markRegionGC = false; doCheck = false; })
        else pkgs.sbcl;
      tools = pkgs: [ (sbcl pkgs) pkgs.clisp pkgs.ecl pkgs.gnumake pkgs.git pkgs.curl pkgs.gnutar pkgs.gzip ];
    in {
      packages = each (pkgs: {
        toolchain = pkgs.buildEnv { name = "shen-cl-toolchain"; paths = tools pkgs; };
        default = pkgs.buildEnv { name = "shen-cl-toolchain"; paths = tools pkgs; };
      });
      devShells = each (pkgs: { default = pkgs.mkShell { packages = tools pkgs; }; });
    };
}
