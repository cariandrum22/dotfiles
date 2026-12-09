"""Retire legacy Claudius-managed Antigravity skills after current sync succeeds."""

from __future__ import annotations

import argparse
import contextlib
import json
import secrets
import shutil
import tempfile
from datetime import UTC, datetime
from pathlib import Path

MANIFEST_NAME = ".claudius-managed-files.json"
IN_PROGRESS_PREFIX = "in-progress-"
RETIRED_PREFIX = "retired-"


def validate_managed_path(raw: object) -> Path:
    """Validate one relative POSIX file path from a Claudius manifest."""
    if not isinstance(raw, str) or not raw:
        message = f"Invalid managed file entry: {raw!r}"
        raise ValueError(message)
    invalid_syntax = (
        raw.startswith("/")
        or raw.endswith("/")
        or "\\" in raw
        or "\x00" in raw
        or "//" in raw
    )
    parts = raw.split("/")
    if (
        invalid_syntax
        or any(part in {"", ".", ".."} for part in parts)
        or parts == [MANIFEST_NAME]
    ):
        message = f"Unsafe managed file path: {raw!r}"
        raise ValueError(message)
    return Path(*parts)


def load_manifest(manifest_path: Path) -> list[Path]:
    """Load and validate a version-1 Claudius managed-files manifest."""
    if manifest_path.is_symlink() or not manifest_path.is_file():
        message = f"Manifest must be a regular file: {manifest_path}"
        raise ValueError(message)
    data = json.loads(manifest_path.read_text(encoding="utf-8"))
    if not isinstance(data, dict):
        message = f"Manifest root must be an object: {manifest_path}"
        raise TypeError(message)
    version = data.get("version")
    if type(version) is not int or version != 1:
        message = f"Unsupported Claudius manifest version: {version!r}"
        raise ValueError(message)
    managed_files = data.get("managed_files")
    if not isinstance(managed_files, list):
        message = f"Manifest managed_files must be a list: {manifest_path}"
        raise TypeError(message)
    entries: list[Path] = []
    seen: set[Path] = set()
    for raw in managed_files:
        relative = validate_managed_path(raw)
        if relative not in seen:
            seen.add(relative)
            entries.append(relative)
    return entries


def _ensure_outside(archive_resolved: Path, target_resolved: Path, label: str) -> None:
    """Reject an archive root that overlaps a skill discovery directory."""
    if archive_resolved == target_resolved or archive_resolved.is_relative_to(
        target_resolved,
    ):
        message = f"Archive root must be outside {label} skills directory"
        raise ValueError(message)


def validate_directories(
    legacy_dir: Path,
    current_dir: Path,
    archive_root: Path,
) -> None:
    """Verify current sync succeeded and archive root is outside discovery paths."""
    if current_dir.is_symlink() or not current_dir.is_dir():
        message = f"Current skills directory does not exist: {current_dir}"
        raise ValueError(message)
    load_manifest(current_dir / MANIFEST_NAME)
    if archive_root.is_symlink() or (
        archive_root.exists() and not archive_root.is_dir()
    ):
        message = f"Archive root must be a regular directory: {archive_root}"
        raise ValueError(message)
    legacy_resolved = legacy_dir.resolve()
    current_resolved = current_dir.resolve()
    archive_resolved = archive_root.resolve()
    if legacy_resolved == current_resolved:
        message = "Legacy and current skills directories must differ"
        raise ValueError(message)
    _ensure_outside(archive_resolved, legacy_resolved, "legacy")
    _ensure_outside(archive_resolved, current_resolved, "current")


def check_managed_entry(legacy_dir: Path, relative: Path) -> bool:
    """Check one managed entry inside legacy_dir; return whether it exists."""
    cursor = legacy_dir
    for part in relative.parts[:-1]:
        cursor /= part
        if cursor.is_symlink():
            message = f"Refusing to traverse symlinked directory: {relative}"
            raise ValueError(message)
        if not cursor.exists():
            return False
        if not cursor.is_dir():
            message = f"Expected directory along managed path: {relative}"
            raise ValueError(message)
    target = legacy_dir / relative
    if not target.exists() and not target.is_symlink():
        return False
    if target.is_dir() and not target.is_symlink():
        message = f"Managed path is a directory, not a file: {relative}"
        raise ValueError(message)
    return True


def collect_existing_managed_files(
    legacy_dir: Path,
    entries: list[Path],
) -> list[Path]:
    """Validate all manifest paths before moving and return those present on disk."""
    return [
        relative for relative in entries if check_managed_entry(legacy_dir, relative)
    ]


def prune_empty_parents(directory: Path, stop_at: Path) -> None:
    """Remove empty parent directories strictly below stop_at."""
    current = directory
    while current != stop_at:
        try:
            current.rmdir()
        except OSError:
            break
        current = current.parent


def find_in_progress_batch(archive_root: Path) -> Path | None:
    """Return the single interrupted batch directory in archive_root, if any."""
    if not archive_root.exists() and not archive_root.is_symlink():
        return None
    if archive_root.is_symlink() or not archive_root.is_dir():
        message = f"Archive root must be a regular directory: {archive_root}"
        raise ValueError(message)
    candidates = sorted(
        entry
        for entry in archive_root.iterdir()
        if entry.name.startswith(IN_PROGRESS_PREFIX)
    )
    if not candidates:
        return None
    if len(candidates) > 1:
        message = f"Multiple interrupted retirement batches in {archive_root}"
        raise ValueError(message)
    batch = candidates[0]
    if batch.is_symlink() or not batch.is_dir():
        message = f"Interrupted batch must be a regular directory: {batch}"
        raise ValueError(message)
    return batch


def prepare_staging_batch(
    archive_root: Path,
    in_progress: Path | None,
    existing_files: list[Path],
) -> Path:
    """Resume an interrupted batch or create a new staging directory."""
    if in_progress is not None:
        staged_manifest = in_progress / MANIFEST_NAME
        if staged_manifest.exists() or staged_manifest.is_symlink():
            message = f"Interrupted batch already contains manifest: {staged_manifest}"
            raise ValueError(message)
        for relative in existing_files:
            destination = in_progress / relative
            if destination.exists() or destination.is_symlink():
                message = f"Refusing to overwrite staged file: {destination}"
                raise ValueError(message)
        return in_progress
    archive_root.mkdir(parents=True, exist_ok=True)
    timestamp = datetime.now(tz=UTC).strftime("%Y%m%dT%H%M%SZ")
    return Path(
        tempfile.mkdtemp(prefix=f"{IN_PROGRESS_PREFIX}{timestamp}-", dir=archive_root),
    )


def finalize_batch(staging_dir: Path) -> Path:
    """Rename a completed staging batch into its final retired directory name."""
    suffix = staging_dir.name.removeprefix(IN_PROGRESS_PREFIX)
    final_dir = staging_dir.with_name(f"{RETIRED_PREFIX}{suffix}")
    while final_dir.exists() or final_dir.is_symlink():
        timestamp = datetime.now(tz=UTC).strftime("%Y%m%dT%H%M%SZ")
        final_dir = staging_dir.with_name(
            f"{RETIRED_PREFIX}{timestamp}-{secrets.token_hex(4)}",
        )
    staging_dir.rename(final_dir)
    return final_dir


def _finalize_orphan_batch(in_progress: Path, legacy_dir: Path) -> Path:
    """Finalize a batch interrupted between moving the manifest and renaming."""
    staged_manifest = in_progress / MANIFEST_NAME
    if staged_manifest.is_symlink() or not staged_manifest.is_file():
        message = f"Interrupted batch is missing manifest: {in_progress}"
        raise ValueError(message)
    final_dir = finalize_batch(in_progress)
    if legacy_dir.exists() and not legacy_dir.is_symlink():
        with contextlib.suppress(OSError):
            legacy_dir.rmdir()
    return final_dir


def retire_legacy_skills(
    legacy_dir: Path,
    current_dir: Path,
    archive_root: Path,
) -> Path | None:
    """Move only Claudius-managed legacy files out of skill discovery."""
    if legacy_dir.is_symlink() or (legacy_dir.exists() and not legacy_dir.is_dir()):
        message = f"Legacy skills path must be a regular directory: {legacy_dir}"
        raise ValueError(message)

    manifest_path = legacy_dir / MANIFEST_NAME
    has_legacy_manifest = legacy_dir.exists() and (
        manifest_path.exists() or manifest_path.is_symlink()
    )
    in_progress = find_in_progress_batch(archive_root)

    if not has_legacy_manifest:
        if in_progress is None:
            return None
        return _finalize_orphan_batch(in_progress, legacy_dir)

    validate_directories(legacy_dir, current_dir, archive_root)
    entries = load_manifest(manifest_path)
    existing_files = collect_existing_managed_files(legacy_dir, entries)
    staging_dir = prepare_staging_batch(archive_root, in_progress, existing_files)

    for relative in existing_files:
        source = legacy_dir / relative
        destination = staging_dir / relative
        destination.parent.mkdir(parents=True, exist_ok=True)
        shutil.move(str(source), str(destination))
        prune_empty_parents(source.parent, legacy_dir)

    shutil.move(str(manifest_path), str(staging_dir / MANIFEST_NAME))
    final_dir = finalize_batch(staging_dir)
    with contextlib.suppress(OSError):
        legacy_dir.rmdir()
    return final_dir


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--legacy-dir", required=True, type=Path)
    parser.add_argument("--current-dir", required=True, type=Path)
    parser.add_argument("--archive-root", required=True, type=Path)
    arguments = parser.parse_args()
    retire_legacy_skills(
        arguments.legacy_dir,
        arguments.current_dir,
        arguments.archive_root,
    )
