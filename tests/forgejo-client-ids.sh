#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."
# Pure evaluation only. Check the same selector Home Manager calls.
nix-instantiate --eval --strict --expr '
  let
    select = import ./home/forgejo-cli/client-id.nix;
    hosts = [ "utsuho" "kyuusaku" "shiori" "fujiwara" "chiyari" "mari" ];
    ids = map select hosts;
    unique = builtins.listToAttrs (map (name: { inherit name; value = true; }) ids);
  in
  assert builtins.all (id: builtins.match "[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}" id != null) ids;
  assert builtins.length (builtins.attrNames unique) == 6;
  assert !(builtins.elem "23d7b03d-a351-4ac2-8d84-53fb9a8ce945" ids);
  assert !(builtins.tryEval (select "unregistered")).success;
  true
'
grep -Fq 'import ./home/forgejo-cli/client-id.nix machine.hostname' home.nix
