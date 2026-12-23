#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."

# Evaluate the actual managed text for every exported home. Adding a host
# automatically subjects it to the same selector and uniqueness checks.
rendered=$(nix eval --json .#homeConfigurations --apply '
  builtins.mapAttrs (_: home: home.config.xdg.configFile."forgejo-cli/client_ids".text)
')
# The interpolations below belong to Nix.
# shellcheck disable=SC2016
nix-instantiate --eval --strict --argstr rendered "$rendered" --expr '
  { rendered }:
  let
    select = import ./home/forgejo-cli/client-id.nix;
    files = builtins.fromJSON rendered;
    hosts = builtins.attrNames files;
    ids = map select hosts;
    unique = builtins.listToAttrs (map (name: { inherit name; value = true; }) ids);
  in
  assert hosts != [];
  assert builtins.all (host: files.${host} == "forge.ko.ag ${select host}\n") hosts;
  assert builtins.all (id: builtins.match "[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}" id != null) ids;
  assert builtins.length (builtins.attrNames unique) == builtins.length hosts;
  assert !(builtins.elem "23d7b03d-a351-4ac2-8d84-53fb9a8ce945" ids);
  assert !(builtins.tryEval (select "unregistered")).success;
  true
'
