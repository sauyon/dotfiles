#!/usr/bin/env python3
"""Migrate recovery keys from a Cryptomator vault into a KDBX 4 (Argon2id) database.

Designed to keep passphrases and plaintext recovery material off persistent disk
and out of process argv/environ/transcripts:

  - Staging and FUSE mounts live in a 0700 directory under $XDG_RUNTIME_DIR
    (tmpfs, RAM-only) or /dev/shm.
  - Passphrases are read directly from the controlling TTY via getpass (or from
    explicitly provided fd/file seams for automated tests), never argv/environ.
  - Every file in the vault is stored in a KDBX 4.0 database (AES-256 +
    Argon2id) both as an exact binary attachment (lossless, SHA-256 verified)
    and, for UTF-8 text files <= 256 KiB, as the entry's Notes field so
    recovery codes and AGE-SECRET-KEY lines are directly readable in KeePassXC,
    KeePassDX, and Strongbox.
  - Immediately after saving, the script re-opens the .kdbx file, verifies KDBX
    format/cipher/KDF and every attachment's SHA-256 byte-for-byte, and checks
    compatibility with `keepassxc-cli db-info` when available.
  - Refuses to write a .kdbx inside the dotfiles git repository, refuses to
    clobber an existing .kdbx unless --force is passed, and refuses symlinks
    escaping the source directory.
"""

from __future__ import annotations

import argparse
import getpass
import hashlib
import json
import os
import shutil
import signal
import subprocess
import sys
import tempfile
import time
from datetime import datetime, timezone
from pathlib import Path

from pykeepass import PyKeePass, create_database
from pykeepass.kdbx_parsing import kdf_uuids

SKIP_FILENAMES = {".DS_Store", "Thumbs.db", "desktop.ini"}
MAX_TEXT_NOTES_BYTES = 256 * 1024
DEFAULT_FUSE_MOUNTER = "org.cryptomator.frontend.fuse.mount.LinuxFuseMountProvider"
DRIVE_FOLDER_MIME = "application/vnd.google-apps.folder"
KDBX_MIME = "application/x-keepass2"


def eprint(*args: object) -> None:
    print(*args, file=sys.stderr)


def find_repo_root(start: Path) -> Path | None:
    cur = start.resolve()
    for candidate in (cur, *cur.parents):
        if (candidate / "flake.nix").is_file() and (candidate / ".sops.yaml").is_file():
            return candidate
    return None


def ensure_safe_output_path(output: Path, *, force: bool, repo_root: Path | None) -> Path:
    resolved = output.expanduser().resolve()
    if repo_root is not None:
        try:
            resolved.relative_to(repo_root.resolve())
        except ValueError:
            pass
        else:
            raise SystemExit(
                f"refusing to write a KeePass database inside the dotfiles repo: {resolved}"
            )
    if resolved.exists() and not force:
        raise SystemExit(
            f"output database already exists (pass --force to overwrite): {resolved}"
        )
    if resolved.is_dir():
        raise SystemExit(f"output path is a directory: {resolved}")
    return resolved


def pick_tmpfs_base() -> Path:
    """Prefer RAM-backed tmpfs so decrypted staging never touches SSD/btrfs."""
    for candidate in (os.environ.get("XDG_RUNTIME_DIR"), "/dev/shm"):
        if candidate:
            p = Path(candidate)
            if p.is_dir() and os.access(p, os.W_OK | os.X_OK):
                return p
    eprint(
        "warning: neither $XDG_RUNTIME_DIR nor /dev/shm is writable; falling back to system temp dir"
    )
    return Path(tempfile.gettempdir())


def is_mountpoint(path: Path) -> bool:
    if not path.exists():
        return False
    try:
        return os.stat(path).st_dev != os.stat(path.parent).st_dev
    except OSError:
        return False


def secure_unlink(path: Path) -> None:
    try:
        if path.is_file():
            size = path.stat().st_size
            with path.open("r+b") as fh:
                fh.write(b"\x00" * max(size, 64))
                fh.flush()
            path.unlink()
    except OSError:
        try:
            path.unlink(missing_ok=True)
        except OSError:
            pass


def read_secret(prompt: str, *, confirm: bool = False, password_file: str | None = None) -> str:
    if password_file is not None:
        if password_file == "-":
            raw = sys.stdin.readline()
        else:
            raw = Path(password_file).read_text(encoding="utf-8")
        pw = raw.rstrip("\r\n")
        if not pw:
            raise SystemExit(f"empty passphrase from {password_file}")
        return pw

    pw = getpass.getpass(prompt)
    if not pw:
        raise SystemExit("passphrase cannot be empty")
    if confirm:
        pw2 = getpass.getpass("Confirm KeePass master passphrase: ")
        if pw != pw2:
            raise SystemExit("passphrases do not match")
    return pw


def find_vault_root(root: Path) -> Path:
    """Locate the directory containing vault.cryptomator inside root."""
    if (root / "vault.cryptomator").is_file():
        return root
    found = [p.parent for p in sorted(root.rglob("vault.cryptomator"))]
    if len(found) == 1:
        return found[0]
    if not found:
        raise SystemExit(f"no vault.cryptomator found under {root}")
    raise SystemExit(
        f"found multiple vault.cryptomator files under {root}: {', '.join(str(p) for p in found)}"
    )


def run_gwscli_json(gwscli_bin: str, args: list[str]) -> dict[str, object]:
    proc = subprocess.run(
        [gwscli_bin, *args],
        capture_output=True,
        text=True,
        check=False,
    )
    if proc.returncode != 0:
        detail = (proc.stderr or proc.stdout).strip()
        raise SystemExit(
            f"gwscli {' '.join(args[:2])} failed (exit {proc.returncode}): {detail}\n"
            "If unauthenticated, run `gwscli auth login drive` in your terminal first."
        )
    try:
        return json.loads(proc.stdout)
    except json.JSONDecodeError as exc:
        raise SystemExit(
            f"gwscli {' '.join(args[:2])} returned non-JSON output: {exc}\n{proc.stdout[:400]}"
        ) from exc


def gwscli_search_all(gwscli_bin: str, query: str) -> list[dict[str, object]]:
    seen: dict[str, dict[str, object]] = {}
    page_token: str | None = None
    while True:
        args = [
            "drive",
            "search_files",
            "--query",
            query,
            "--excludeContentSnippets",
            "--pageSize",
            "100",
        ]
        if page_token:
            args.extend(["--pageToken", page_token])
        data = run_gwscli_json(gwscli_bin, args)
        for item in data.get("files") or []:
            fid = item.get("id")
            if isinstance(fid, str):
                seen[fid] = item
        nxt = data.get("nextPageToken")
        if not nxt:
            break
        page_token = str(nxt)
    return list(seen.values())


def discover_drive_vault_folder(gwscli_bin: str) -> str:
    eprint("Searching Google Drive for vault.cryptomator via gwscli...")
    matches = gwscli_search_all(gwscli_bin, "title = 'vault.cryptomator' and trashed = false")
    parents: list[tuple[str, str]] = []
    for item in matches:
        pid = item.get("parentId")
        if isinstance(pid, str) and pid:
            parents.append((pid, str(item.get("id", ""))))
    if not parents:
        raise SystemExit(
            "no vault.cryptomator found in Google Drive (pass --drive-vault-id <FOLDER_ID> if nested differently)"
        )
    unique_parents = sorted({p for p, _ in parents})
    if len(unique_parents) > 1:
        raise SystemExit(
            "multiple Cryptomator vaults found in Google Drive; pass --drive-vault-id explicitly: "
            + ", ".join(unique_parents)
        )
    folder_id = unique_parents[0]
    eprint(f"Found Cryptomator vault folder on Drive: {folder_id}")
    return folder_id


def download_drive_folder_recursive(
    gwscli_bin: str, folder_id: str, dest_dir: Path
) -> int:
    dest_dir.mkdir(mode=0o700, parents=True, exist_ok=True)
    children = gwscli_search_all(
        gwscli_bin, f"parentId = '{folder_id}' and trashed = false"
    )
    children.sort(key=lambda f: (str(f.get("title", "")), str(f.get("id", ""))))
    count = 0
    for item in children:
        fid = str(item.get("id", ""))
        title = str(item.get("title", ""))
        mime = str(item.get("mimeType", ""))
        if not fid or not title:
            continue
        if "/" in title or title in (".", ".."):
            raise SystemExit(f"refusing unsafe Drive filename: {title!r} ({fid})")
        target = dest_dir / title
        if mime == DRIVE_FOLDER_MIME:
            count += download_drive_folder_recursive(gwscli_bin, fid, target)
        else:
            proc = subprocess.run(
                [
                    gwscli_bin,
                    "drive",
                    "download_file_content",
                    "--fileId",
                    fid,
                    "-o",
                    str(target),
                ],
                capture_output=True,
                text=True,
                check=False,
            )
            if proc.returncode != 0:
                detail = (proc.stderr or proc.stdout).strip()
                raise SystemExit(
                    f"gwscli failed to download {title} ({fid}): {detail}"
                )
            count += 1
    return count


def download_drive_vault(folder_id: str, staging_dir: Path, gwscli_bin: str) -> Path:
    dl_dir = staging_dir / "vault-download"
    dl_dir.mkdir(mode=0o700, parents=True, exist_ok=True)
    eprint(f"Downloading Cryptomator vault ({folder_id}) from Google Drive into tmpfs via gwscli...")
    nfiles = download_drive_folder_recursive(gwscli_bin, folder_id, dl_dir)
    eprint(f"Downloaded {nfiles} encrypted vault file(s) into tmpfs.")
    return find_vault_root(dl_dir)


def unmount_fuse(mount_point: Path, proc: subprocess.Popen[bytes] | None) -> None:
    if proc is not None and proc.poll() is None:
        try:
            proc.send_signal(signal.SIGTERM)
            proc.wait(timeout=10)
        except subprocess.TimeoutExpired:
            proc.kill()
            proc.wait(timeout=5)
        except OSError:
            pass

    if is_mountpoint(mount_point):
        for tool in ("fusermount3", "fusermount", "umount"):
            bin_path = shutil.which(tool)
            if not bin_path:
                continue
            args = [bin_path, "-u", str(mount_point)] if tool != "umount" else [bin_path, str(mount_point)]
            r = subprocess.run(args, capture_output=True, check=False)
            if r.returncode == 0 and not is_mountpoint(mount_point):
                break

    if is_mountpoint(mount_point):
        eprint(
            f"WARNING: {mount_point} is still mounted; skipping deletion of staging directory "
            f"so we never delete through a live mount. Unmount manually with: fusermount3 -u {mount_point}"
        )


def mount_cryptomator_vault(
    vault_dir: Path,
    staging_dir: Path,
    passphrase: str,
    cryptomator_bin: str,
    mounter: str,
    timeout_s: float = 30.0,
) -> tuple[Path, subprocess.Popen[bytes]]:
    mount_point = staging_dir / "mnt"
    mount_point.mkdir(mode=0o700, parents=True, exist_ok=True)

    pw_file = staging_dir / ".cryptomator-pw"
    fd = os.open(pw_file, os.O_WRONLY | os.O_CREAT | os.O_TRUNC, 0o600)
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as fh:
            fh.write(passphrase)
    except Exception:
        secure_unlink(pw_file)
        raise

    cmd = [
        cryptomator_bin,
        "unlock",
        f"--password:file={pw_file}",
        f"--mounter={mounter}",
        f"--mountPoint={mount_point}",
        str(vault_dir),
    ]
    eprint("Unlocking Cryptomator vault onto tmpfs mount...")
    proc = subprocess.Popen(
        cmd,
        stdin=subprocess.DEVNULL,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
    )

    deadline = time.monotonic() + timeout_s
    try:
        while time.monotonic() < deadline:
            if is_mountpoint(mount_point):
                secure_unlink(pw_file)
                return mount_point, proc
            if proc.poll() is not None:
                stdout_b, stderr_b = proc.communicate(timeout=2)
                err_txt = (stderr_b or stdout_b).decode("utf-8", errors="replace").strip()
                raise SystemExit(
                    f"cryptomator-cli exited ({proc.returncode}) before mounting: {err_txt}"
                )
            time.sleep(0.2)

        unmount_fuse(mount_point, proc)
        raise SystemExit(f"timed out after {timeout_s:.0f}s waiting for Cryptomator FUSE mount")
    except BaseException:
        secure_unlink(pw_file)
        raise


def collect_source_files(source_dir: Path) -> list[tuple[Path, Path]]:
    """Return sorted list of (relative_path, absolute_path) for regular files."""
    root_resolved = source_dir.resolve()
    files: list[tuple[Path, Path]] = []

    for dirpath, dirnames, filenames in os.walk(root_resolved, followlinks=False):
        dirnames.sort()
        filenames.sort()
        cur_dir = Path(dirpath)

        # Refuse symlinked directories rather than silently following or skipping them.
        for dname in list(dirnames):
            dpath = cur_dir / dname
            if dpath.is_symlink():
                target = dpath.resolve()
                try:
                    target.relative_to(root_resolved)
                except ValueError:
                    raise SystemExit(f"refusing symlink escaping source vault: {dpath} -> {target}")
                raise SystemExit(f"refusing directory symlink inside source vault: {dpath}")

        for fname in filenames:
            if fname in SKIP_FILENAMES:
                continue
            fpath = cur_dir / fname
            if fpath.is_symlink():
                target = fpath.resolve()
                try:
                    target.relative_to(root_resolved)
                except ValueError:
                    raise SystemExit(f"refusing symlink escaping source vault: {fpath} -> {target}")
                raise SystemExit(f"refusing file symlink inside source vault: {fpath}")
            if not fpath.is_file():
                continue
            rel = fpath.relative_to(root_resolved)
            files.append((rel, fpath))

    return files


def maybe_decode_text_note(raw: bytes) -> str | None:
    """Return UTF-8 text if the payload is clean, reasonably-sized text; else None."""
    if len(raw) > MAX_TEXT_NOTES_BYTES or b"\x00" in raw:
        return None
    try:
        text = raw.decode("utf-8")
    except UnicodeDecodeError:
        return None
    return text


def get_or_create_group(kp: PyKeePass, parts: tuple[str, ...]):
    group = kp.root_group
    for part in parts:
        child = kp.find_groups(name=part, group=group, recursive=False, first=True)
        if child is None:
            child = kp.add_group(group, part)
        group = child
    return group


def configure_kdbx4_argon2id(
    kp: PyKeePass,
    *,
    db_name: str,
    memory_mib: int,
    iterations: int,
    parallelism: int,
) -> None:
    if kp.version != (4, 0):
        raise SystemExit(f"expected KDBX 4.0 template, got {kp.version}")
    kdf = kp.kdbx.header.value.dynamic_header.kdf_parameters.data.dict
    kdf["$UUID"].value = kdf_uuids["argon2id"]
    kdf["M"].value = memory_mib * 1024 * 1024
    kdf["I"].value = iterations
    kdf["P"].value = parallelism
    kdf["V"].value = 0x13

    now = datetime.now(timezone.utc)
    kp.database_name = db_name
    kp.root_group.name = db_name
    kp.root_group.ctime = now
    kp.root_group.mtime = now
    kp.root_group.atime = now


def migrate_directory(
    source_dir: Path,
    output_kdbx: Path,
    master_password: str,
    *,
    db_name: str,
    memory_mib: int,
    iterations: int,
    parallelism: int,
    keepassxc_cli: str | None,
) -> list[dict[str, object]]:
    files = collect_source_files(source_dir)
    if not files:
        raise SystemExit(f"no files found in {source_dir}; refusing to create an empty database")

    output_kdbx.parent.mkdir(parents=True, exist_ok=True)
    tmp_out = output_kdbx.parent / f".{output_kdbx.name}.tmp.{os.getpid()}"

    manifest: list[dict[str, object]] = []
    old_umask = os.umask(0o077)
    try:
        kp = create_database(str(tmp_out), password=master_password)
        configure_kdbx4_argon2id(
            kp,
            db_name=db_name,
            memory_mib=memory_mib,
            iterations=iterations,
            parallelism=parallelism,
        )

        for rel, abs_path in files:
            raw = abs_path.read_bytes()
            digest = hashlib.sha256(raw).hexdigest()
            note_text = maybe_decode_text_note(raw)

            group = get_or_create_group(kp, rel.parent.parts)
            entry = kp.add_entry(
                group,
                title=rel.name,
                username="",
                password="",
                notes=note_text or "",
            )
            entry.set_custom_property("original_path", rel.as_posix())
            entry.set_custom_property("sha256", digest)
            binary_id = kp.add_binary(raw)
            entry.add_attachment(binary_id, rel.name)

            manifest.append(
                {
                    "path": rel.as_posix(),
                    "group_parts": rel.parent.parts,
                    "title": rel.name,
                    "size": len(raw),
                    "sha256": digest,
                    "has_notes": note_text is not None,
                    "expected_notes": note_text,
                }
            )

        kp.save()
        os.chmod(tmp_out, 0o600)
        os.replace(tmp_out, output_kdbx)
    except BaseException:
        tmp_out.unlink(missing_ok=True)
        raise
    finally:
        os.umask(old_umask)

    # Round-trip cryptographic verification against the saved file on disk.
    verify_kdbx(
        output_kdbx,
        master_password,
        manifest,
        keepassxc_cli=keepassxc_cli,
    )
    return manifest


def verify_kdbx(
    kdbx_path: Path,
    master_password: str,
    manifest: list[dict[str, object]],
    *,
    keepassxc_cli: str | None,
) -> None:
    kp = PyKeePass(str(kdbx_path), password=master_password)
    if kp.version != (4, 0):
        raise SystemExit(f"verification failed: expected KDBX (4, 0), got {kp.version}")
    if kp.kdf_algorithm != "argon2id":
        raise SystemExit(f"verification failed: expected argon2id KDF, got {kp.kdf_algorithm}")
    if kp.encryption_algorithm != "aes256":
        raise SystemExit(
            f"verification failed: expected aes256 cipher, got {kp.encryption_algorithm}"
        )

    entries = kp.entries
    if len(entries) != len(manifest):
        raise SystemExit(
            f"verification failed: entry count mismatch (db={len(entries)}, source={len(manifest)})"
        )

    by_orig_path = {}
    for entry in entries:
        orig = entry.get_custom_property("original_path")
        if orig in by_orig_path:
            raise SystemExit(f"verification failed: duplicate entry for {orig}")
        by_orig_path[orig] = entry

    for item in manifest:
        orig = str(item["path"])
        entry = by_orig_path.get(orig)
        if entry is None:
            raise SystemExit(f"verification failed: missing entry for {orig}")
        attachments = {att.filename: att.data for att in entry.attachments}
        title = str(item["title"])
        if title not in attachments:
            raise SystemExit(f"verification failed: missing attachment {title} on {orig}")
        got_digest = hashlib.sha256(attachments[title]).hexdigest()
        if got_digest != item["sha256"]:
            raise SystemExit(
                f"verification failed: SHA-256 mismatch for {orig} "
                f"(want {item['sha256']}, got {got_digest})"
            )
        if item["has_notes"] and entry.notes != item["expected_notes"]:
            raise SystemExit(f"verification failed: Notes text mismatch for {orig}")

    if keepassxc_cli:
        proc = subprocess.run(
            [keepassxc_cli, "db-info", "-q", str(kdbx_path)],
            input=(master_password + "\n").encode("utf-8"),
            capture_output=True,
            check=False,
        )
        if proc.returncode != 0:
            err = proc.stderr.decode("utf-8", errors="replace").strip()
            raise SystemExit(f"verification failed: keepassxc-cli could not open database: {err}")
        info = proc.stdout.decode("utf-8", errors="replace")
        if "Argon2id" not in info:
            raise SystemExit(
                f"verification failed: keepassxc-cli db-info did not report Argon2id:\n{info}"
            )


def upload_to_drive(kdbx_path: Path, gwscli_bin: str, parent_id: str | None) -> str:
    args = [
        "drive",
        "create_file",
        "--title",
        kdbx_path.name,
        "--contentMimeType",
        KDBX_MIME,
        "--disableConversionToGoogleType",
        "--filePath",
        str(kdbx_path),
    ]
    if parent_id:
        args.extend(["--parentId", parent_id])
    eprint(f"Uploading encrypted {kdbx_path.name} to Google Drive via gwscli...")
    data = run_gwscli_json(gwscli_bin, args)
    fid = data.get("id")
    if not isinstance(fid, str) or not fid:
        raise SystemExit(f"gwscli drive create_file returned no file id: {data}")
    return fid


def parse_args(argv: list[str]) -> argparse.Namespace:
    p = argparse.ArgumentParser(
        description="Migrate recovery keys from a Cryptomator vault into a KDBX 4 (Argon2id) KeePass database."
    )
    src = p.add_mutually_exclusive_group(required=True)
    src.add_argument(
        "--drive-auto",
        action="store_true",
        help="Auto-locate vault.cryptomator on Google Drive via gwscli and download its parent folder into tmpfs",
    )
    src.add_argument(
        "--drive-vault-id",
        help="Google Drive folder ID of the Cryptomator vault (downloaded via gwscli into tmpfs)",
    )
    src.add_argument(
        "--vault-dir",
        type=Path,
        help="Local path to an encrypted Cryptomator vault directory (containing vault.cryptomator)",
    )
    src.add_argument(
        "--plaintext-dir",
        type=Path,
        help="Path to an already-unlocked/mounted Cryptomator directory (skips cryptomator-cli)",
    )

    p.add_argument(
        "-o",
        "--output",
        type=Path,
        required=True,
        help="Destination path for the new .kdbx database (must be outside the dotfiles repo)",
    )
    p.add_argument(
        "--force",
        action="store_true",
        help="Overwrite --output if it already exists",
    )
    p.add_argument(
        "--db-name",
        default="Recovery Keys",
        help="Database name stored in KDBX metadata (default: 'Recovery Keys')",
    )
    p.add_argument(
        "--argon2-memory-mib",
        type=int,
        default=64,
        help="Argon2id memory cost in MiB (default: 64)",
    )
    p.add_argument(
        "--argon2-iterations",
        type=int,
        default=10,
        help="Argon2id time cost / iterations (default: 10)",
    )
    p.add_argument(
        "--argon2-parallelism",
        type=int,
        default=4,
        help="Argon2id parallelism / threads (default: 4)",
    )
    p.add_argument(
        "--mounter",
        default=DEFAULT_FUSE_MOUNTER,
        help=f"cryptomator-cli mounter class (default: {DEFAULT_FUSE_MOUNTER})",
    )
    p.add_argument(
        "--upload-drive",
        action="store_true",
        help="Upload the verified .kdbx file to Google Drive via gwscli",
    )
    p.add_argument(
        "--drive-parent",
        help="Optional Google Drive parent folder ID when using --upload-drive",
    )
    # Test/automation seams (prefer interactive TTY prompts for real runs).
    p.add_argument("--cryptomator-password-file", help=argparse.SUPPRESS)
    p.add_argument("--keepass-password-file", help=argparse.SUPPRESS)
    p.add_argument("--cryptomator-bin", default=shutil.which("cryptomator-cli") or "cryptomator-cli")
    p.add_argument("--gwscli-bin", default=shutil.which("gwscli") or "gwscli")
    p.add_argument("--keepassxc-cli", default=shutil.which("keepassxc-cli") or "")
    return p.parse_args(argv)


def main(argv: list[str]) -> int:
    args = parse_args(argv)
    if args.drive_parent and not args.upload_drive:
        raise SystemExit("--drive-parent requires --upload-drive")
    if args.argon2_memory_mib < 16 or args.argon2_iterations < 1 or args.argon2_parallelism < 1:
        raise SystemExit("invalid Argon2id parameters")

    repo_root = find_repo_root(Path(__file__).parent)
    output_kdbx = ensure_safe_output_path(args.output, force=args.force, repo_root=repo_root)

    needs_cryptomator = args.drive_auto or args.drive_vault_id is not None or args.vault_dir is not None
    needs_gwscli = args.drive_auto or args.drive_vault_id is not None or args.upload_drive

    if needs_cryptomator and not shutil.which(args.cryptomator_bin):
        raise SystemExit(f"cryptomator-cli not found: {args.cryptomator_bin}")
    if needs_gwscli and not shutil.which(args.gwscli_bin):
        raise SystemExit(f"gwscli not found: {args.gwscli_bin}")

    keepassxc_cli = args.keepassxc_cli if (args.keepassxc_cli and shutil.which(args.keepassxc_cli)) else None

    cryptomator_pw: str | None = None
    if needs_cryptomator:
        cryptomator_pw = read_secret(
            "Cryptomator vault passphrase: ",
            confirm=False,
            password_file=args.cryptomator_password_file,
        )

    keepass_pw = read_secret(
        "New KeePass master passphrase: ",
        confirm=(args.keepass_password_file is None),
        password_file=args.keepass_password_file,
    )

    staging_dir: Path | None = None
    mount_point: Path | None = None
    fuse_proc: subprocess.Popen[bytes] | None = None

    try:
        if args.plaintext_dir is not None:
            source_dir = args.plaintext_dir.expanduser().resolve()
            if not source_dir.is_dir():
                raise SystemExit(f"plaintext directory does not exist: {source_dir}")
        else:
            tmpfs_base = pick_tmpfs_base()
            staging_dir = Path(tempfile.mkdtemp(prefix="migrate-kdbx.", dir=tmpfs_base))
            os.chmod(staging_dir, 0o700)

            if args.drive_auto or args.drive_vault_id is not None:
                folder_id = args.drive_vault_id or discover_drive_vault_folder(args.gwscli_bin)
                vault_dir = download_drive_vault(folder_id, staging_dir, args.gwscli_bin)
            else:
                vault_dir = find_vault_root(args.vault_dir.expanduser().resolve())

            assert cryptomator_pw is not None
            mount_point, fuse_proc = mount_cryptomator_vault(
                vault_dir,
                staging_dir,
                cryptomator_pw,
                args.cryptomator_bin,
                args.mounter,
            )
            source_dir = mount_point

        manifest = migrate_directory(
            source_dir,
            output_kdbx,
            keepass_pw,
            db_name=args.db_name,
            memory_mib=args.argon2_memory_mib,
            iterations=args.argon2_iterations,
            parallelism=args.argon2_parallelism,
            keepassxc_cli=keepassxc_cli,
        )
    finally:
        if mount_point is not None:
            unmount_fuse(mount_point, fuse_proc)
        if staging_dir is not None and (mount_point is None or not is_mountpoint(mount_point)):
            shutil.rmtree(staging_dir, ignore_errors=True)

    print(f"Created and verified {output_kdbx} (mode 0600, KDBX 4.0, AES-256, Argon2id)")
    print(f"Migrated {len(manifest)} file(s):")
    for item in manifest:
        kind = "notes+attachment" if item["has_notes"] else "attachment-only"
        print(f"  - {item['path']} ({item['size']} bytes, {kind}, sha256:{str(item['sha256'])[:12]}...)")

    if keepassxc_cli:
        print("Verified open + Argon2id metadata via keepassxc-cli db-info.")
    else:
        print("Note: keepassxc-cli not on PATH; verified via pykeepass round-trip only.")

    if args.upload_drive:
        file_id = upload_to_drive(output_kdbx, args.gwscli_bin, args.drive_parent)
        print(f"Uploaded to Google Drive (file id: {file_id})")
        print("Next: verify you can re-download and open the Drive copy in KeePassXC,")
        print("then run `gwscli auth logout` if you do not want a Drive token cached on disk.")

    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
