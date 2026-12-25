{ lib, pkgs, ... }:

# Microsoft Research's Freehand (`freehand-ai` on PyPI, binary `freehand`):
# minimalist coding-agent harness giving frontier models a ~200-word runtime
# prompt, a single bash tool, and self-managed context.
#
# Not in nixpkgs yet, so packaged directly from the PyPI sdist with the
# optional `vertex` extra (`google-auth[requests]`) included so
# `freehand login vertex` / `vertex-claude` work out of the box.
#
# Upstream pins `anthropic>=1.13,<2` because Anthropic Python SDK 2.x changes
# API-key authentication in a way that breaks compatible endpoints expecting
# `x-api-key`. Locked nixpkgs ships `anthropic` 2.3.0, so we carry a local
# 1.17.0 override scoped to Freehand's closure rather than downgrading
# nixpkgs globally. Drop `anthropic_1` once upstream raises the upper bound.
#
# To bump:
#   curl -fsSL https://pypi.org/pypi/freehand-ai/json | jq '{
#     version: .info.version,
#     requires_dist: .info.requires_dist,
#     sdist: (.urls[] | select(.packagetype == "sdist") | {filename, sha256: .digests.sha256})
#   }'
#   nix hash convert --hash-algo sha256 --to sri <sha256>
let
  version = "0.1.6";

  anthropic_1 = pkgs.python3Packages.anthropic.overridePythonAttrs (old: rec {
    version = "1.17.0";
    src = pkgs.fetchPypi {
      pname = "anthropic";
      inherit version;
      hash = "sha256-3Pd6dN3omp/RJAX8p5iwEnJaEH98lIhFQjSnTidcIWM=";
    };
    # Do not inherit nixpkgs patches targeting 2.x.
    patches = [ ];
    # Skip upstream's large mock test suite on this compatibility pin;
    # freehand's pythonImportsCheck and tests/freehand.sh verify the import and <2 pin.
    doCheck = false;
  });

  freehand = pkgs.python3Packages.buildPythonApplication {
    pname = "freehand-ai";
    inherit version;
    pyproject = true;

    src = pkgs.fetchPypi {
      pname = "freehand_ai";
      inherit version;
      hash = "sha256-gynoSpiX08FuYjVEYr0PnA/ALiV1Gt3XyBlcZP3Fr7U=";
    };

    build-system = with pkgs.python3Packages; [ setuptools ];

    dependencies =
      (with pkgs.python3Packages; [
        prompt-toolkit
        rich
        anthropic_1
        pillow
        google-auth
      ])
      ++ pkgs.python3Packages.google-auth.optional-dependencies.requests;

    # PyPI sdist does not ship upstream tests; pythonRuntimeDepsCheck and
    # pythonImportsCheck verify dependency pins (including anthropic <2) and
    # imports during build.
    doCheck = false;

    pythonImportsCheck = [
      "freehand"
      "freehand.cli"
      "freehand.runtime.agent"
      "anthropic"
      "PIL"
      "google.auth"
      "requests"
    ];

    meta = {
      description = "Minimalist AI coding agent harness that leaves decisions to the model";
      homepage = "https://github.com/microsoft/FreeHand";
      license = lib.licenses.mit;
      mainProgram = "freehand";
      platforms = lib.platforms.unix;
    };
  };
in
{
  home.packages = [ freehand ];
}
