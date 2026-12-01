"""Validate committed amadeus_schema/build/catalog JSON; atomically publish to inst.

No Amadeus authoring catalogs, LinkML generator, provider code, RDS or source
validation receipts are used. The source repository's exact schema is the contract.
"""

from __future__ import annotations

import argparse
import ctypes
import hashlib
from importlib.metadata import version as package_version
import json
import math
import os
from pathlib import Path, PurePosixPath
import platform
import re
import shutil
import subprocess
import sys
import tempfile
from urllib.parse import unquote

from jsonschema import FormatChecker
from jsonschema.validators import validator_for
from referencing import Registry, Resource

SOURCE_REPOSITORY = "NIEHS/amadeus_schema"
SOURCE_DIRECTORY = Path("build/catalog")
DESTINATION = Path("inst/schema-catalog")
SCHEMA_FILE = "amadeus_schema.schema.json"
MANIFEST = "catalog_validation_manifest.json"
REPORT = "catalog_validation_report.json"
UPSTREAM_REPORTS = {
    "catalog_build_manifest.json",
    "catalog_validation.json",
    "metadata_gap_report.json",
}


class SyncError(ValueError):
    pass


def require(condition, message):
    if not condition:
        raise SyncError(message)


def digest(data):
    return hashlib.sha256(data).hexdigest()


def strict_json(data, label):
    def pairs(items):
        result = {}
        for key, value in items:
            require(key not in result, f"{label}: duplicate JSON key {key!r}")
            result[key] = value
        return result

    def bad_constant(value):
        raise SyncError(f"{label}: non-JSON numeric constant {value}")

    def finite_float(value):
        parsed = float(value)
        require(math.isfinite(parsed), f"{label}: non-finite JSON number {value}")
        return parsed

    try:
        return json.loads(
            data.decode("utf-8"),
            object_pairs_hook=pairs,
            parse_constant=bad_constant,
            parse_float=finite_float,
        )
    except (UnicodeError, json.JSONDecodeError) as exc:
        raise SyncError(f"{label}: malformed UTF-8 JSON: {exc}") from exc


def json_bytes(value):
    return (
        json.dumps(value, indent=2, ensure_ascii=False, allow_nan=False) + "\n"
    ).encode()


def git(repo, *args, binary=False, env=None):
    process = subprocess.run(
        ["git", "-C", str(repo), *args], capture_output=True, env=env
    )
    if process.returncode:
        # Never echo credential-bearing remote URLs or command arguments.
        raise SyncError(
            f"Git operation {args[0]} failed: {process.stderr.decode(errors='replace').strip()}"
        )
    return process.stdout if binary else process.stdout.decode().strip()


def repository_name(remote):
    match = re.fullmatch(
        r"(?:https://github\.com/|git@github\.com:)([^/]+/[^/]+?)(?:\.git)?/?", remote
    )
    return match.group(1) if match else None


def safe_relative(name):
    path = PurePosixPath(name)
    require(
        name and not path.is_absolute() and ".." not in path.parts and "\\" not in name,
        f"Unsafe source-relative path: {name!r}",
    )
    return Path(*path.parts)


def source_artifacts(source, repository=SOURCE_REPOSITORY, schema_file=SCHEMA_FILE):
    source = Path(source).resolve(strict=True)
    require(
        repository_name(git(source, "remote", "get-url", "origin")) == repository,
        f"Source must be a checkout of {repository}, not Amadeus or an authoring directory",
    )
    require(
        Path(git(source, "rev-parse", "--show-toplevel")).resolve() == source,
        "Source argument must identify the separate schema repository root",
    )
    commit = git(source, "rev-parse", "HEAD")
    require(
        re.fullmatch("[0-9a-f]{40}", commit), "Cannot identify immutable source commit"
    )
    schema_relative = safe_relative(schema_file)
    require(
        schema_relative.as_posix() not in {MANIFEST, REPORT, *UPSTREAM_REPORTS},
        "Schema artifact filename collides with validation metadata",
    )
    root = source / SOURCE_DIRECTORY
    for directory in (source / "build", root):
        require(
            directory.is_dir() and not directory.is_symlink(),
            f"Expected a real source directory: {directory}",
        )
    files = {}
    for path in sorted(root.rglob("*")):
        require(
            not path.is_symlink(),
            f"Source symlink is not allowed: {path.relative_to(source)}",
        )
        if path.is_file() and path.suffix.lower() == ".json":
            relative = path.relative_to(root).as_posix()
            if relative in UPSTREAM_REPORTS:
                continue  # Never trust an upstream PASS receipt as validation.
            require(path.is_file(), f"Expected regular file: {relative}")
            files[relative] = path.read_bytes()
    require(
        schema_relative.as_posix() in files,
        f"Missing source schema: build/catalog/{schema_relative.as_posix()}",
    )
    tracked = git(
        source, "ls-tree", "-r", "-z", "--name-only", commit, "--", "build/catalog"
    ).split("\0")
    expected = {
        Path(p).relative_to(SOURCE_DIRECTORY).as_posix()
        for p in tracked
        if p.lower().endswith(".json")
        and Path(p).relative_to(SOURCE_DIRECTORY).as_posix() not in UPSTREAM_REPORTS
    }
    require(
        set(files) == expected,
        "Source JSON inventory differs from its commit (untracked, missing or renamed local files)",
    )
    for name, data in files.items():
        recorded = git(source, "show", f"{commit}:build/catalog/{name}", binary=True)
        require(data == recorded, f"Uncommitted source artifact: build/catalog/{name}")
    schema_data = files.pop(schema_relative.as_posix())
    require(
        not any(n.lower().endswith(".schema.json") for n in files),
        "Additional JSON Schemas need an explicit routing contract; refusing to treat a schema as a catalog",
    )
    require(
        any(Path(n).name == "global_catalog.json" for n in files),
        "No global catalog found in source build/catalog",
    )
    require(
        any(Path(n).name != "global_catalog.json" for n in files),
        "No dataset catalogs found in source build/catalog",
    )
    require(
        MANIFEST not in files and REPORT not in files,
        "Source catalog name collides with validation metadata",
    )
    return (
        {"repository": repository, "commit": commit, "directory": "build/catalog"},
        schema_relative.as_posix(),
        schema_data,
        files,
    )


def checked_schema(data, label):
    schema = strict_json(data, label)
    require(isinstance(schema, dict), f"{label}: schema must be a JSON object")
    dialect = schema.get("$schema")
    require(isinstance(dialect, str), f"{label}: missing declared $schema meta-schema")
    cls = validator_for(schema, default=None)
    require(cls is not None, f"{label}: unsupported declared meta-schema {dialect!r}")
    try:
        cls.check_schema(schema)
    except Exception as exc:
        raise SyncError(f"{label}: invalid schema against {dialect}: {exc}") from exc
    version = schema.get("version")
    require(
        isinstance(version, str) and bool(version.strip()),
        f"{label}: missing nonempty root version; catalog version cannot be inferred from filenames or metamodel_version",
    )
    declaration = schema.get("properties", {}).get("schema_version", {})
    if "const" in declaration:
        require(
            declaration["const"] == version,
            f"{label}: version and schema_version.const disagree",
        )
    if "enum" in declaration:
        require(
            declaration["enum"] == [version],
            f"{label}: schema_version.enum is ambiguous or disagrees with version",
        )
    # Empty registry: validation must not silently fetch mutable remote schemas.
    identity = schema.get("$id", "urn:amadeus:catalog-schema")
    resource = Resource.from_contents(schema)
    registry = Registry().with_resource(identity, resource).crawl()
    resolver = registry.resolver(identity)

    def references(resource, scoped_resolver):
        node = resource.contents
        if isinstance(node, dict):
            for name, value in node.items():
                if name in ("$ref", "$dynamicRef", "$recursiveRef"):
                    require(
                        isinstance(value, str) and value.startswith("#"),
                        f"{label}: external schema reference {value!r} is unsupported; publish a self-contained schema",
                    )
                    try:
                        scoped_resolver.lookup(value)
                    except Exception as exc:
                        raise SyncError(
                            f"{label}: unresolved schema reference {value}: {exc}"
                        ) from exc
            if "format" in node:
                require(
                    node["format"] in FormatChecker.checkers,
                    f"{label}: no installed checker for format {node['format']!r}",
                )
        for child in resource.subresources():
            references(child, scoped_resolver.in_subresource(child))

    references(resource, resolver)
    return (
        cls(schema, format_checker=FormatChecker(), registry=registry),
        version,
        dialect,
    )


def validate(source, repository=SOURCE_REPOSITORY, schema_file=SCHEMA_FILE):
    provenance, schema_name, schema_data, catalogs = source_artifacts(
        source, repository, schema_file
    )
    validator, version, dialect = checked_schema(
        schema_data, f"build/catalog/{schema_name}"
    )
    inventory = {}
    failures = []
    for name, data in catalogs.items():
        try:
            document = strict_json(data, f"build/catalog/{name}")
            require(isinstance(document, dict), f"{name}: catalog must be an object")
            require(
                type(document.get("schema_version")) is str
                and document["schema_version"] == version,
                f"{name}: schema_version {document.get('schema_version')!r} must exactly equal schema version {version!r}",
            )
            errors = list(validator.iter_errors(document))
            require(
                not errors,
                f"{name}: schema violations: "
                + "; ".join(
                    f"/{'/'.join(map(str, e.absolute_path))}: {e.message}"
                    for e in errors[:10]
                ),
            )
            inventory[name] = {"sha256": digest(data), "size_bytes": len(data)}
        except (ValueError, TypeError) as exc:
            failures.append(str(exc))
    require(not failures, "\n".join(failures))
    schema_hash = digest(schema_data)
    files = {schema_name: schema_data, **catalogs}
    manifest = {
        "manifest_version": 1,
        "source": provenance,
        "schema_artifact": schema_name,
        "schema_version": version,
        "schema_sha256": schema_hash,
        "validator_sha256": digest(Path(__file__).read_bytes()),
        "jsonschema_version": package_version("jsonschema"),
        "python_version": platform.python_version(),
        "catalog_files": inventory,
    }
    report = {
        "status": "PASS",
        "source": provenance,
        "schema_artifact": schema_name,
        "schema_version": version,
        "schema_sha256": schema_hash,
        "validator_sha256": manifest["validator_sha256"],
        "jsonschema_version": manifest["jsonschema_version"],
        "python_version": manifest["python_version"],
        "declared_meta_schema": dialect,
        "catalogs_validated": len(inventory),
        "checks": [
            "committed source artifact bytes",
            "strict JSON and duplicate-key rejection",
            "schema meta-schema validation",
            "closed schema references",
            "every catalog against the same schema",
            "exact schema version equality",
        ],
        "scope": "JSON/schema validation; no claim of live URL resolution, scientific completeness, decoder correctness or R/backend execution.",
    }
    files[MANIFEST] = json_bytes(manifest)
    files[REPORT] = json_bytes(report)
    return files


def verify_bundle(folder):
    folder = Path(folder)
    files = {
        p.relative_to(folder).as_posix(): p.read_bytes()
        for p in folder.rglob("*")
        if p.is_file()
    }
    require(
        not any(p.is_symlink() for p in folder.rglob("*")),
        "Published bundle contains a symlink",
    )
    require(MANIFEST in files and REPORT in files, "Missing validation manifest/report")
    manifest = strict_json(files[MANIFEST], MANIFEST)
    report = strict_json(files[REPORT], REPORT)
    schema_name = manifest["schema_artifact"]
    safe_relative(schema_name)
    require(schema_name in files, "Published schema is missing")
    schema_hash = digest(files[schema_name])
    require(
        schema_hash == manifest["schema_sha256"] == report["schema_sha256"],
        "Schema SHA-256 mismatch between artifact, manifest and report",
    )
    require(report["status"] == "PASS", "Publication report is not PASS")
    require(
        report["validator_sha256"]
        == manifest["validator_sha256"]
        == digest(Path(__file__).read_bytes()),
        "Bundle was not validated by the current validator",
    )
    require(
        report["jsonschema_version"]
        == manifest["jsonschema_version"]
        == package_version("jsonschema"),
        "Bundle validator dependency version mismatch",
    )
    require(
        report["source"] == manifest["source"]
        and report["schema_artifact"] == schema_name,
        "Manifest/report source or schema identity mismatch",
    )
    require(
        set(files) == {schema_name, MANIFEST, REPORT, *manifest["catalog_files"]},
        "Published file inventory mismatch",
    )
    validator, version, dialect = checked_schema(files[schema_name], schema_name)
    require(
        version == manifest["schema_version"] == report["schema_version"],
        "Published schema version mismatch",
    )
    require(
        dialect == report["declared_meta_schema"], "Published schema dialect mismatch"
    )
    require(
        len(manifest["catalog_files"]) == report["catalogs_validated"],
        "Published validation count mismatch",
    )
    for name, metadata in manifest["catalog_files"].items():
        safe_relative(name)
        raw = files[name]
        require(
            digest(raw) == metadata["sha256"] and len(raw) == metadata["size_bytes"],
            f"Published catalog checksum mismatch: {name}",
        )
        document = strict_json(raw, name)
        require(
            document.get("schema_version") == version,
            f"Published catalog version mismatch: {name}",
        )
        errors = list(validator.iter_errors(document))
        require(not errors, f"Published catalog schema failure: {name}")
    return files


def exchange_directories(first, second):
    """Atomically swap two existing directories; never use a two-rename gap."""
    libc = ctypes.CDLL(None, use_errno=True)
    if platform.system() == "Linux" and hasattr(libc, "renameat2"):
        function = libc.renameat2
        function.argtypes = [
            ctypes.c_int,
            ctypes.c_char_p,
            ctypes.c_int,
            ctypes.c_char_p,
            ctypes.c_uint,
        ]
        result = function(-100, os.fsencode(first), -100, os.fsencode(second), 2)
    elif platform.system() == "Darwin" and hasattr(libc, "renamex_np"):
        function = libc.renamex_np
        function.argtypes = [ctypes.c_char_p, ctypes.c_char_p, ctypes.c_uint]
        result = function(os.fsencode(first), os.fsencode(second), 2)
    else:
        raise SyncError(
            "Atomic directory exchange is unavailable; existing publication is unchanged"
        )
    if result:
        error = ctypes.get_errno()
        raise OSError(error, os.strerror(error))


def publish(files, amadeus):
    amadeus = Path(amadeus).resolve(strict=True)
    inst = amadeus / "inst"
    require(not inst.is_symlink(), "inst must not be a symlink")
    inst.mkdir(exist_ok=True)
    destination = amadeus / DESTINATION
    require(not destination.is_symlink(), "Destination must not be a symlink")
    staged = Path(tempfile.mkdtemp(prefix=".catalog-sync-", dir=inst))
    try:
        for name, data in files.items():
            target = staged / safe_relative(name)
            target.parent.mkdir(parents=True, exist_ok=True)
            with target.open("xb") as handle:
                handle.write(data)
                handle.flush()
                os.fsync(handle.fileno())
        require(
            verify_bundle(staged) == files,
            "Staged bytes differ from validated source artifacts",
        )
        if destination.exists():
            require(destination.is_dir(), "Destination is not a directory")
            require(
                not any(p.is_symlink() for p in destination.rglob("*")),
                "Existing publication contains a symlink",
            )
            previous = {
                p.relative_to(destination).as_posix(): p.read_bytes()
                for p in destination.rglob("*")
                if p.is_file()
            }
            if previous == files:
                return False
            exchange_directories(staged, destination)
        else:
            os.replace(staged, destination)
        return True
    finally:
        if staged.exists():
            shutil.rmtree(staged, ignore_errors=True)


def synchronize(source, amadeus, repository=SOURCE_REPOSITORY, schema_file=SCHEMA_FILE):
    source_path = Path(source).resolve(strict=True)
    amadeus_path = Path(amadeus).resolve(strict=True)
    require(
        source_path != amadeus_path,
        "Source and destination repositories must be distinct",
    )
    files = validate(source_path, repository, schema_file)
    changed = publish(files, amadeus_path)
    report = strict_json(files[REPORT], REPORT)
    return {
        "status": "PASS",
        "changed": changed,
        "destination": str(amadeus_path / DESTINATION),
        "schema_sha256": report["schema_sha256"],
        "source_commit": report["source"]["commit"],
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--source-checkout", type=Path, required=True)
    parser.add_argument("--amadeus-checkout", type=Path, required=True)
    parser.add_argument("--source-repository", default=SOURCE_REPOSITORY)
    parser.add_argument("--schema-file", default=SCHEMA_FILE)
    parser.add_argument("--diagnostics", type=Path, required=True)
    args = parser.parse_args()
    if args.diagnostics.resolve().is_relative_to(
        (args.amadeus_checkout / "inst").resolve()
    ):
        parser.error(
            "--diagnostics must be outside inst; failed validation must not alter publication files"
        )
    try:
        result = synchronize(
            args.source_checkout,
            args.amadeus_checkout,
            args.source_repository,
            args.schema_file,
        )
    except Exception as exc:
        result = {
            "status": "FAIL",
            "phase": "catalog validation/publication",
            "source_checkout": str(args.source_checkout),
            "source_directory": "build/catalog",
            "destination": str(args.amadeus_checkout / DESTINATION),
            "error_type": type(exc).__name__,
            "error": str(exc),
            "expected": "Complete committed source catalog set validates against the preserved schema; destination changes atomically only after all checks pass.",
        }
    # Retain execution context and the exact schema even when validation fails.
    try:
        if result["status"] == "PASS":
            result["preserved_schema_artifact"] = str(
                args.amadeus_checkout / DESTINATION / args.schema_file
            )
        else:
            result["source_commit"] = git(args.source_checkout, "rev-parse", "HEAD")
        candidate = (
            args.source_checkout / SOURCE_DIRECTORY / safe_relative(args.schema_file)
        )
        if (
            result["status"] != "PASS"
            and candidate.resolve().is_relative_to(args.source_checkout.resolve())
            and candidate.is_file()
        ):
            require(
                not any(
                    p.is_symlink()
                    for p in (
                        candidate,
                        candidate.parent,
                        args.source_checkout / "build",
                    )
                ),
                "Cannot preserve a symlinked schema",
            )
            raw_schema = candidate.read_bytes()
            result["schema_sha256"] = digest(raw_schema)
            args.diagnostics.parent.mkdir(parents=True, exist_ok=True)
            schema_receipt = args.diagnostics.with_suffix(".schema.json")
            schema_receipt.write_bytes(raw_schema)
            result["preserved_schema_artifact"] = str(schema_receipt)
    except Exception as exc:
        result["context_note"] = str(exc)
    args.diagnostics.parent.mkdir(parents=True, exist_ok=True)
    result["python_version"] = platform.python_version()
    result["jsonschema_version"] = package_version("jsonschema")
    args.diagnostics.write_bytes(json_bytes(result))
    print(json.dumps(result, indent=2))
    return 0 if result["status"] == "PASS" else 1


if __name__ == "__main__":
    raise SystemExit(main())
