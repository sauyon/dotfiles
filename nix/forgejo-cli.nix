# forgejo-cli (binary: `fj`), built from our fork instead of nixpkgs' v0.6.0.
#
# The fork (forge.ko.ag/sauyon/forgejo-cli) carries three
# changes upstream does not have yet:
#
#   * All key-store readers and writers use one persistent sibling keys.lock.
#     Updates reload under flock and publish keys.json by atomic rename with
#     file and directory fsync. OAuth refresh has a 15s deadline and the lock
#     wait is capped at 60s. Browser login waits outside the critical section.
#   * `fj git-credential <get|store|erase>`, a real git credential helper, which
#     is what lets home.nix's shim be a one-line `exec` instead of 55 lines of
#     jq-and-flock.  See the comment there for why that mattered.
#   * `fj auth login` prints the authorize URL instead of only handing it to
#     xdg-open, and a failed launch is a warning rather than a hard error.
#     Upstream, the URL never reaches the terminal, so the login is unusable
#     whenever the default browser profile is not signed in to the instance --
#     and xdg-open exits 0 having opened the wrong profile, so fj cannot even
#     detect that case.  The message carries the ssh -L line too, because over
#     SSH the callback resolves 127.0.0.1 to the *client*.  Same commit hoists
#     the callback bind out of the spawned task, where a port conflict surfaced
#     as `Option::unwrap()` on `None` with nothing naming the port.
#
# Why a fork rather than a patch: the first attempt patched Cargo.toml to add
# `fs2` for flock(2), which forced a hand-maintained Cargo.lock and a
# patch file that silently rots against every nixpkgs bump.  std's
# `File::try_lock` (stable since 1.89, and nixpkgs' rustc is 1.98) removes the
# dependency entirely, and the fork keeps the change as rebaseable history.
#
# Bumping `rev`, all three in one commit or the build fails:
#   1. rev below
#   2. hash:  nix-prefetch-url --unpack \
#        https://forge.ko.ag/sauyon/forgejo-cli/archive/<rev>.tar.gz
#      then: nix hash to-sri --type sha256 <base32-output>
#   3. cp the fork's Cargo.lock to ../forgejo-cli-Cargo.lock -- cargoSetupHook
#      runs `cargo --frozen`, which refuses to reconcile a lockfile that
#      disagrees with the vendored tree.
#
# `base` is the package we derive from, passed separately from `pkgs` on
# purpose: instantiated from an overlay, `pkgs` is that overlay's `final`, and
# `final.forgejo-cli` is *this* expression, so taking the base from `pkgs` would
# define the package in terms of itself.  Eval then dies with "infinite
# recursion" at the first site that forces it, which is home.nix's
# `home.packages` rather than anywhere near here.  The overlay hands us
# `prev.forgejo-cli`; a direct import with plain nixpkgs keeps the default.
{ pkgs, base ? pkgs.forgejo-cli }:

let
  rev = "5dd487c200f3ad11b725b0384f69cc37231356f2";
in
base.overrideAttrs (old: {
  # The fork's Cargo.toml version, not nixpkgs': nixpkgs' versionCheckHook
  # greps `fj version` for this string, and a fork rev built under nixpkgs'
  # newer version label (0.7.0 at the 5adc508 bump) fails that check.
  version = "0.8.0-dev";
  src = pkgs.fetchFromGitea {
    domain = "forge.ko.ag";
    owner = "sauyon";
    repo = "forgejo-cli";
    inherit rev;
    hash = "sha256-EY8QWhYXerQuAsXaqKXn+6f57P2EqclSnUK5ziuq7hE=";
  };

  # nixpkgs derives cargoDeps from its own cargoHash against v0.6.0's lockfile.
  # The fork is 72 commits past that tag and its lock differs by ~400 lines, so
  # the vendored tree has to be rebuilt from the fork's own lock, copied in
  # beside this file.  Passing cargoDeps explicitly also shadows the cargoHash
  # path in buildRustPackage, so the stale hash is harmless.
  cargoDeps = pkgs.rustPlatform.importCargoLock {
    lockFile = ../forgejo-cli-Cargo.lock;
  };

  # The fork isolates HOME on Darwin and XDG_DATA_HOME on Linux, so
  # both platforms run the credential and concurrency tests.
  # Build-time facts about $out belong here rather than in tests/ (see README's
  # "## Tests").  Both assertions below are about the contract home.nix depends
  # on, and both would have caught shipping nixpkgs' fj by mistake.
  doInstallCheck = true;
  installCheckPhase = (old.installCheckPhase or "") + ''
    runHook preInstallCheck

    # 1. The subcommand exists at all. Without it the credential wrapper in
    #    home.nix execs into a clap error and every git push to forge.ko.ag
    #    fails authentication.
    $out/bin/fj git-credential --help > /dev/null \
      || { echo "fj has no git-credential subcommand -- wrong source?" >&2; exit 1; }

    # 2. With no key store, `get` exits 0 and says nothing. This is git's rule,
    #    not ours: a helper that exits nonzero aborts the whole operation
    #    instead of falling through, and anything on stdout that is not
    #    key=value corrupts the protocol.
    export HOME="$TMPDIR/fj-check"
    export XDG_DATA_HOME="$HOME/share"
    mkdir -p "$XDG_DATA_HOME"
    # Not named `out`: that is stdenv's own variable for the output path, and
    # clobbering it here would break every later phase.
    answer=$(printf 'protocol=https\nhost=forge.invalid\n\n' \
      | $out/bin/fj git-credential get) \
      || { echo "git-credential get exited nonzero with no key store" >&2; exit 1; }
    [ -z "$answer" ] \
      || { echo "git-credential get printed with no key store: $answer" >&2; exit 1; }

    runHook postInstallCheck
  '';
})
