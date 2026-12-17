"""Generate and strictly validate catalogs against an explicit saved schema.

Reviewed YAML drives dataset/global JSON, RDS and discovery projections. This
standalone module owns generation, semantic/scientific checks, strict saved-JSON
validation, schema/version/hash integrity, provenance and gap reporting.
See README_catalog_workflow_2.md for the maintained CLI.
"""

from __future__ import annotations

import argparse
import copy
import hashlib
import importlib.metadata
import importlib.util
import json
import math
import os
from pathlib import Path
import runpy
import shutil
import subprocess
import sys

import yaml
from jsonschema import Draft201909Validator, FormatChecker
from linkml.generators.jsonschemagen import JsonSchemaGenerator

ROOT = Path(__file__).resolve().parents[1]
SOURCES = Path(
    os.environ.get("AMADEUS_CATALOG_SOURCE_DIR", ROOT / "global_dataset_catalogs")
).resolve()
EVIDENCE = ROOT / "dataset_spec_objects"
SCHEMA_ROOT = Path(
    os.environ.get("AMADEUS_CATALOG_SCHEMA_ROOT", ROOT / "amadeus_schema")
).resolve()
SCHEMA = SCHEMA_ROOT / "src/amadeus_schema/schema/amadeus_schema.yaml"
COLLECTIONS = (
    "data_sources",
    "products",
    "grid_definitions",
    "canonical_variables",
    "product_variables",
    "assets",
    "privacy_profiles",
)
HANDLE_FIELDS = (
    "schema_version",
    "data_sources",
    "products",
    "grid_definitions",
    "privacy_profiles",
)
CLASS_COLLECTION = dict(
    zip(
        (
            "DataSource",
            "Product",
            "GridDefinition",
            "CanonicalVariable",
            "ProductVariable",
            "Asset",
            "PrivacyProfile",
        ),
        COLLECTIONS,
    )
)


class UniqueLoader(yaml.SafeLoader):
    """Reject duplicate YAML mapping keys instead of silently discarding data."""


def input_name(path):
    """Identify explicit external inputs without recording machine-specific paths."""
    path = Path(path).resolve()
    if path.is_relative_to(ROOT):
        return str(path.relative_to(ROOT))
    if path.is_relative_to(SOURCES):
        return "catalog-inputs/" + path.relative_to(SOURCES).as_posix()
    if path.is_relative_to(SCHEMA_ROOT):
        return "schema-repository/" + path.relative_to(SCHEMA_ROOT).as_posix()
    raise ValueError(f"Input is outside the configured repositories: {path}")


def unique_mapping(loader, node, deep=False):
    result = {}
    for key_node, value_node in node.value:
        key = loader.construct_object(key_node, deep=deep)
        if key in result:
            raise ValueError(f"Duplicate YAML key: {key!r}")
        result[key] = loader.construct_object(value_node, deep=deep)
    return result


UniqueLoader.add_constructor(
    yaml.resolver.BaseResolver.DEFAULT_MAPPING_TAG, unique_mapping
)


def load(path):
    return yaml.load(Path(path).read_text(), Loader=UniqueLoader)


def require(condition, message):
    if not condition:
        raise ValueError(message)


def module(path, name):
    spec = importlib.util.spec_from_file_location(name, path)
    result = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(result)
    return result


def registry():
    # Keep the existing dataset membership registry; do not invoke its old main().
    return tuple(
        sorted(
            module(
                ROOT / "validated_catalog_handles/validate_catalogs.py",
                "catalog_membership",
            ).DATASETS
        )
    )


def load_bundles(folder):
    paths = {
        p.stem: p for p in Path(folder).glob("*.yaml") if p.stem != "global_catalog"
    }
    require(
        set(paths) == set(registry()),
        "Dataset YAML filenames differ from the DATASETS registry",
    )
    return {name: load(paths[name]) for name in sorted(paths)}


def assemble(bundles):
    versions = {b.get("schema_version") for b in bundles.values()}
    require(
        len(versions) == 1 and None not in versions,
        "Missing/conflicting schema_version",
    )
    united = {"schema_version": versions.pop()}
    for collection in COLLECTIONS:
        if collection == "privacy_profiles" and not any(
            collection in b for b in bundles.values()
        ):
            continue  # Legacy catalogs retain their original parsed shape.
        records = {}
        for family in sorted(bundles):
            seen = set()
            for record in bundles[family].get(collection) or []:
                identity = record["id"]
                require(
                    identity not in seen,
                    f"Duplicate {collection} ID within {family}: {identity}",
                )
                seen.add(identity)
                require(
                    identity not in records or records[identity] == record,
                    f"Conflicting shared definition: {identity}",
                )
                records[identity] = copy.deepcopy(record)
        united[collection] = list(records.values())
    return united


def handle(bundle):
    return {k: v for k, v in bundle.items() if k in HANDLE_FIELDS}


def apply_privacy_profiles(bundles, profile_registry):
    """Apply an explicit registry without overwriting references or scientific metadata."""
    require(
        set(profile_registry) == {"schema_version", "privacy_profiles"},
        "Profile registry must contain only schema_version and privacy_profiles",
    )
    profiles = profile_registry["privacy_profiles"]
    require(
        isinstance(profiles, list) and len(profiles) == 1,
        "Default assignment requires exactly one reviewed placeholder profile",
    )
    for bundle in bundles.values():
        require(
            bundle["schema_version"] == profile_registry["schema_version"],
            "Profile schema version mismatch",
        )
        prior = bundle.get("privacy_profiles") or []
        existing = {p["id"]: p for p in prior}
        require(
            len(existing) == len(prior),
            "Duplicate privacy_profiles ID before registry assignment",
        )
        for profile in profiles:
            require(
                profile["id"] not in existing or existing[profile["id"]] == profile,
                "Profile registry conflicts with an existing definition",
            )
            existing[profile["id"]] = copy.deepcopy(profile)
        bundle["privacy_profiles"] = list(existing.values())
        for product in bundle.get("products", []):
            product.setdefault("privacy_profile", profiles[0]["id"])


def check_references(bundle, slots):
    privacy = module(SCHEMA_ROOT / "scripts/validate_privacy.py", "catalog_privacy")
    privacy.check_public_catalog(bundle)
    formats = module(SCHEMA_ROOT / "scripts/validate_formats.py", "catalog_formats")
    formats.check_catalog_formats(bundle)
    indexed = {c: {r["id"]: r for r in bundle.get(c) or []} for c in COLLECTIONS}
    all_ids = [r["id"] for c in COLLECTIONS for r in bundle.get(c) or []]
    require(
        len(all_ids) == len(set(all_ids)),
        "Duplicate ID within/across catalog collections",
    )
    for collection in COLLECTIONS:
        for record in bundle.get(collection) or []:
            for field, value in record.items():
                if value is None:
                    continue
                target = CLASS_COLLECTION.get(slots.get(field, {}).get("range"))
                if target:
                    for ref in value if isinstance(value, list) else [value]:
                        require(
                            ref in indexed[target],
                            f"Unresolved {record['id']}: {field} -> {ref}",
                        )
    for asset in bundle.get("assets", []):
        for identity in asset.get("variables_present", []):
            require(
                indexed["product_variables"][identity]["product"] == asset["product"],
                f"Asset contains a binding from another Product: {asset['id']}",
            )


def strict_json(path):
    """Read UTF-8 JSON, rejecting duplicate keys and non-finite numbers."""

    def pairs(items):
        result = {}
        for key, value in items:
            require(key not in result, f"Duplicate JSON key: {key!r}")
            result[key] = value
        return result

    def number(value):
        parsed = float(value)
        require(math.isfinite(parsed), f"Non-finite JSON number: {value}")
        return parsed

    def constant(value):
        raise ValueError(f"Non-finite JSON constant: {value}")

    try:
        return json.loads(
            Path(path).read_text(encoding="utf-8"),
            object_pairs_hook=pairs,
            parse_constant=constant,
            parse_float=number,
        )
    except ValueError as exc:
        raise ValueError(f"{path}: {exc}") from exc


def artifact_validator(schema_artifact):
    """Validate and load exactly the supplied schema file; never regenerate it."""
    from referencing import Registry

    schema = strict_json(schema_artifact)
    Draft201909Validator.check_schema(schema)
    require(isinstance(schema, dict), "Schema artifact must be an object")
    require(
        schema.get("$schema") == Draft201909Validator.META_SCHEMA["$id"],
        "Schema artifact must declare JSON Schema draft 2019-09",
    )
    require(
        isinstance(schema.get("version"), str) and bool(schema["version"]),
        "Schema artifact must declare a nonempty string version",
    )
    return Draft201909Validator(
        schema,
        format_checker=FormatChecker(),
        registry=Registry(),
    )


def _validate_models(bundles, united, *, schema_artifact=None):
    # The original interface remains compatible; artifact callers never fall back.
    if schema_artifact is None:
        schema = json.loads(JsonSchemaGenerator(str(SCHEMA)).serialize())
        Draft201909Validator.check_schema(schema)
        validator = Draft201909Validator(schema, format_checker=FormatChecker())
    else:
        validator = artifact_validator(schema_artifact)
    slots = {}
    for path in SCHEMA.parent.glob("*.yaml"):
        slots.update(load(path).get("slots", {}))
    documents = [(name, b) for name, b in bundles.items()]
    documents += [("global_catalog", united)]
    documents += [(name + " handle", handle(b)) for name, b in bundles.items()]
    for name, document in documents:
        require(
            not set(document) - {"schema_version", *COLLECTIONS},
            f"{name}: public catalogs cannot contain non-catalog collections",
        )
        if schema_artifact is not None:
            require(
                document.get("schema_version") == validator.schema["version"],
                f"{name}: catalog/schema version mismatch",
            )
        errors = list(validator.iter_errors(document))
        require(
            not errors,
            f"{name}: " + "; ".join(f"{list(e.path)}: {e.message}" for e in errors[:5]),
        )
        check_references(document, slots)
    return {
        "documents_checked": len(documents),
        "schema": input_name(SCHEMA),
        "unique_ids": True,
        "closed_references": True,
        "asset_product_binding_consistency": True,
    }


def validate_reviewed_intake(bundles):
    """Publication guard, separate from generic/legacy schema compatibility."""
    from goes_adp import check_extension, verify_evidence
    from modis_catalog_extension import check_extension as check_modis
    from merra2_temporal_review import check_review

    result = {
        "reviewed_intake": check_extension(bundles),
        "modis_intake": check_modis(bundles["modis"]),
        "intake_evidence_files": verify_evidence(),
    }
    result["merra2_temporal_intake"] = check_review(bundles["merra2"])
    return result


def metadata_report(bundles, united):
    helper = module(
        ROOT / "validated_catalog_handles/validate_catalogs.py", "metadata_readiness"
    )
    flagged = [p for p in united["product_variables"] if p.get("metadata_gaps")]
    affected = {p["canonical_variable"] for p in flagged}
    by_family = {}
    for name, bundle in bundles.items():
        pvs = bundle.get("product_variables", [])
        counts = {}
        for pv in pvs:
            for flag in pv.get("metadata_gaps", []):
                counts[flag] = counts.get(flag, 0) + 1
        by_family[name] = {
            "bindings": len(pvs),
            "flag_counts": counts,
            "absent": sum("metadata_gaps" not in p for p in pvs),
            "empty_list": sum(p.get("metadata_gaps") == [] for p in pvs),
        }
    return {
        "binding_count": len(united["product_variables"]),
        "flagged_binding_count": len(flagged),
        "canonical_variable_count": len(united["canonical_variables"]),
        "canonical_variables_with_flagged_bindings": len(affected),
        "families": by_family,
        "flagged_bindings": [
            {
                "id": p["id"],
                "product": p["product"],
                "canonical_variable": p["canonical_variable"],
                "metadata_gaps": p["metadata_gaps"],
                "catalog_note": p.get("harmonization_note", ""),
            }
            for p in flagged
        ],
        "crs_readiness": helper.crs_requirements(united),
        "scope": "Flags and CRS readiness describe current catalog metadata. They do not certify native arrays, scientific interpretation, observation QA or backend execution.",
    }


def native_checks(bundles, united):
    """Run snapshot-independent checks against retained evidence, not old builders."""
    from format_metadata import scientific_view

    # Frozen provider checkers compare their original science view exactly.
    # New format assertions are validated separately, never rewritten into snapshots.
    bundles = scientific_view(bundles)
    united = assemble(bundles)
    helper = module(
        ROOT / "validated_catalog_handles/validate_catalogs.py", "native_coherence"
    )
    result = helper.import_coherence(united)
    require(
        not result["unresolved_errors"],
        f"Unresolved coherence errors: {result['unresolved_errors']}",
    )
    # Keep both raw checker messages and evidence-scoped time/area resolutions.
    sys.path.insert(0, str(ROOT / "catalog_gap_resolution"))
    check = module(
        ROOT / "catalog_gap_resolution/verify_native.py", "native_gridmet_modis"
    )
    messages = [
        check.check_drought(bundles["gridmet"]),
        check.check_decoders(bundles["modis"]),
    ]
    geos = runpy.run_path(str(EVIDENCE / "geos_review_20261109/verify.py"))
    from geos_collections import check_extension as check_geos, prior_view as prior_geos

    messages.append(check_geos(bundles["geos"]))
    retained_geos = dict(bundles)
    retained_geos["geos"] = prior_geos(bundles["geos"])
    messages.append(geos["check_with_legacy"](retained_geos))
    sys.path.insert(0, str(ROOT / "validated_catalog_handles"))
    science = module(
        ROOT / "validated_catalog_handles/scientific_checks.py",
        "current_scientific_checks",
    )
    from merra2_bindings import check_bindings

    messages.append(check_bindings(bundles["merra2"]))
    from merra2_monthly import check_extension

    messages.append(check_extension(bundles["merra2"]))
    from merra2_statistics_constants import check_additions

    messages.append(check_additions(bundles["merra2"]))
    messages.append(science.check_latest(bundles))
    messages.extend(helper.additional_semantic_checks(bundles))
    return {
        "retained_evidence_checks": messages,
        "coherence": result,
        "scope": "Retained GridMET/MODIS/GEOS and five-family invariants, EDGAR/NARR/PRISM/drought/ecoregion scientific assertions, additional TerraClimate/Koppen/CropScape/MODIS checks and reviewed science/order hashes; not frozen whole-workspace hash gates or live/all-file provider revalidation.",
    }


def write_json(path, data):
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(
        json.dumps(data, indent=2, ensure_ascii=False, allow_nan=False) + "\n"
    )


def r_objects(mode, folder):
    require(
        shutil.which("Rscript") is not None, "Rscript with yaml/jsonlite is required"
    )
    proc = subprocess.run(
        [
            "Rscript",
            str(EVIDENCE / "catalog_workflow.R"),
            mode,
            str(folder),
            str(EVIDENCE / "catalog_updates_20261109/read_catalog.R"),
        ],
        cwd=ROOT,
        text=True,
        capture_output=True,
    )
    require(proc.returncode == 0, proc.stderr or proc.stdout)
    return json.loads(proc.stdout)


def disk_check(base, bundles, united):
    full, handles = base / "global_dataset_catalogs", base / "validated_catalog_handles"
    for name, b in bundles.items():
        require(load(full / f"{name}.yaml") == b, f"Dataset YAML drift: {name}")
        require(
            json.loads((full / f"{name}.json").read_text()) == b,
            f"Dataset JSON drift: {name}",
        )
        require(
            load(handles / f"{name}.yaml") == handle(b),
            f"Discovery projection drift: {name}",
        )
        optional_json = handles / f"{name}.json"
        if optional_json.exists():
            require(
                json.loads(optional_json.read_text()) == handle(b),
                f"Handle JSON drift: {name}",
            )
    for folder in (full, handles):
        require(
            load(folder / "global_catalog.yaml") == united,
            f"Global YAML union drift: {folder}",
        )
        jp = folder / "global_catalog.json"
        require(jp.exists() or folder == handles, "Full global JSON is missing")
        if jp.exists():
            require(
                json.loads(jp.read_text()) == united,
                f"Global JSON union drift: {folder}",
            )


def manifest(bundles, united, output):
    inputs = [p for p in SOURCES.glob("*.yaml") if p.stem != "global_catalog"]
    inputs += list(SCHEMA.parent.glob("*.yaml"))
    inputs += [
        Path(__file__),
        EVIDENCE / "catalog_workflow.R",
        EVIDENCE / "privacy_profiles.yaml",
        EVIDENCE / "format_metadata.py",
        SCHEMA_ROOT / "scripts/validate_formats.py",
        SCHEMA_ROOT / "scripts/validate_privacy.py",
        EVIDENCE / "catalog_updates_20261109/read_catalog.R",
        EVIDENCE / "catalog_requirements.txt",
        ROOT / "validated_catalog_handles/validate_catalogs.py",
        ROOT / "validated_catalog_handles/scientific_checks.py",
        ROOT / "validated_catalog_handles/run_regressions.py",
        ROOT / "dataset_spec_objects/format_metadata/preservation_report.json",
        EVIDENCE / "evidence/nlcd_native_metadata.xml",
    ]
    inputs += sorted((EVIDENCE / "format_metadata/evidence").glob("*"))
    inputs += [EVIDENCE / "merra2_bindings.py", EVIDENCE / "merra2_collections.py"]
    inputs += [EVIDENCE / "merra2_temporal_review.py"]
    temporal_review = EVIDENCE / "merra2_temporal_review_20261128"
    inputs += sorted(p for p in temporal_review.rglob("*") if p.is_file())
    inputs += sorted(
        p
        for p in (EVIDENCE / "merra2_variable_bindings_20261119").iterdir()
        if p.is_file() and p.suffix in (".json", ".html", ".pdf")
    )
    inputs += [
        EVIDENCE / "merra2_monthly.py",
        EVIDENCE / "merra2_monthly_extension_20261119/fetch_evidence.py",
    ]
    inputs += sorted(
        p
        for p in (EVIDENCE / "merra2_monthly_extension_20261119").iterdir()
        if p.is_file() and p.suffix in (".json", ".html", ".pdf")
    )
    inputs += [
        EVIDENCE / "merra2_statistics_constants.py",
        EVIDENCE / "merra2_statistics_constants_20261119/fetch_evidence.py",
    ]
    inputs += sorted(
        p
        for p in (EVIDENCE / "merra2_statistics_constants_20261119").iterdir()
        if p.is_file() and p.suffix in (".json", ".html", ".pdf")
    )
    inputs += [
        EVIDENCE / "geos_collections.py",
        EVIDENCE / "geos_collection_extension_20261120/fetch_evidence.py",
    ]
    inputs += sorted(
        p
        for p in (EVIDENCE / "geos_collection_extension_20261120").iterdir()
        if p.is_file() and p.suffix in (".json", ".html", ".pdf", ".das", ".dds")
    )
    inputs += [EVIDENCE / "goes_adp.py"]
    inputs += [EVIDENCE / "modis_catalog_extension.py"]
    modis_intake = EVIDENCE / "modis_viirs_intake_20261124"
    inputs += [
        modis_intake / name
        for name in (
            "before_catalog.yaml",
            "before_catalog.json",
            "before_catalog.rds",
            "catalog_evidence_receipt.json",
            "manifest.json",
            "supplement_manifest.json",
            "access_probe.json",
        )
    ]
    inputs += sorted(p for p in (modis_intake / "evidence").iterdir() if p.is_file())
    intake = EVIDENCE / "missing_dataset_review_20261123"
    inputs += sorted(
        p for p in intake.iterdir() if p.is_file() and p.suffix in (".py", ".R")
    )
    inputs += [
        intake / name
        for name in (
            "before.json",
            "repository_inventory.json",
            "evidence_manifest.json",
            "details_manifest.json",
            "goes_inventory_manifest.json",
            "goes_scope_manifest.json",
        )
    ]
    inputs += sorted(p for p in (intake / "evidence").iterdir() if p.is_file())
    context = [
        ROOT / "catalog_gap_resolution/policy.json",
        ROOT / "environmental_datasets_table.xlsx",
        ROOT / "catalog_schema_excel_mapping_with_unmapped.xlsx",
    ]
    digest = lambda p: hashlib.sha256(p.read_bytes()).hexdigest()
    return {
        "input_role": "Reviewed dataset YAML is the source. Global YAML is checked for drift but is not used to assemble records.",
        "input_sha256": {input_name(p): digest(p) for p in sorted(inputs)},
        "context_sha256": {
            str(p.relative_to(ROOT)): digest(p) for p in context if p.exists()
        },
        "families": list(bundles),
        "global_counts": {c: len(united.get(c, [])) for c in COLLECTIONS},
        "python_version": sys.version,
        "python_packages": {
            n: importlib.metadata.version(n)
            for n in ("PyYAML", "linkml", "linkml-runtime", "jsonschema")
        },
        "generated_sha256": {
            str(p.relative_to(output)): digest(p)
            for dirname in ("global_dataset_catalogs", "validated_catalog_handles")
            for p in sorted((output / dirname).iterdir())
            if p.suffix in (".yaml", ".json", ".rds")
        },
    }


def validate_source_models(bundles, united):
    """Check authoring objects in memory; publication must use validate_models.

    Kept for isolated schema/privacy/format tests and source review. This does
    not validate saved files or issue a publication integrity receipt.
    """
    return _validate_models(bundles, united)


def sha256(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def schema_identity(base, schema_artifact):
    path = Path(schema_artifact).resolve()
    base = Path(base).resolve()
    return {
        "schema_artifact": str(path.relative_to(base))
        if path.is_relative_to(base)
        else str(path),
        "schema_sha256": sha256(path),
    }


def save_generated_schema(path, schema):
    """Keep artifact bytes when the newly generated schema is identical.

    Compare JSON encodings, not Python equality: schema constants true and 1
    are different contracts. Validation still reloads the saved artifact.
    """
    path = Path(path)
    if path.exists() and json.dumps(strict_json(path), sort_keys=True) == json.dumps(
        schema, sort_keys=True
    ):
        return
    write_json(path, schema)


def validate_models(bundles, united, *, schema_artifact):
    """Validate models against a required saved schema and all semantic checks."""
    require(schema_artifact is not None, "An explicit schema artifact is required")
    return _validate_models(bundles, united, schema_artifact=schema_artifact)


def validate_saved_catalogs(base, *, schema_artifact):
    """Strictly parse and directly validate every JSON in both catalog folders."""
    base = Path(base)
    validator = artifact_validator(schema_artifact)
    slots = {}
    for path in SCHEMA.parent.glob("*.yaml"):
        slots.update(load(path).get("slots", {}))
    checked = []
    for dirname in ("global_dataset_catalogs", "validated_catalog_handles"):
        folder = base / dirname
        require(folder.is_dir(), f"Missing catalog directory: {folder}")
        # Reports in legacy trees are metadata, not catalog documents.
        paths = sorted(
            p
            for p in folder.rglob("*.json")
            if p.name not in {"validation_report.json", "catalog_validation.json"}
        )
        expected = {"global_catalog"}
        if dirname == "global_dataset_catalogs":
            expected.update(registry())
        require(
            expected <= {p.stem for p in folder.glob("*.json")},
            f"Missing saved catalog JSON in {folder}",
        )
        for path in paths:
            document = strict_json(path)
            errors = list(validator.iter_errors(document))
            require(
                not errors,
                f"{path}: "
                + "; ".join(f"{list(e.path)}: {e.message}" for e in errors[:5]),
            )
            require(
                document.get("schema_version") == validator.schema["version"],
                f"{path}: catalog/schema version mismatch",
            )
            require(
                not set(document) - {"schema_version", *COLLECTIONS},
                f"{path}: public catalogs cannot contain non-catalog collections",
            )
            check_references(document, slots)
            checked.append(str(path.relative_to(base)))
    return {
        "documents_checked": len(checked),
        "files": checked,
        "schema_valid": True,
        "versions_match": True,
        "strict_parsing": True,
        "format_validation": True,
    }


def verify_integrity(base, schema_artifact, report_path):
    """Compare actual bytes with manifest and any existing validation receipt."""
    base = Path(base)
    identity = schema_identity(base, schema_artifact)
    record = strict_json(base / "catalog_build_manifest.json")
    for key, value in identity.items():
        require(record.get(key) == value, f"Manifest {key} mismatch")
    generated = record.get("generated_sha256")
    require(isinstance(generated, dict) and bool(generated), "Missing generated hashes")
    actual_paths = {
        str(p.relative_to(base))
        for folder in ("global_dataset_catalogs", "validated_catalog_handles")
        for p in (base / folder).iterdir()
        if p.suffix in (".yaml", ".json", ".rds")
    }
    require(
        set(generated) == actual_paths, "Manifest generated file inventory mismatch"
    )
    for name, digest in generated.items():
        require(
            sha256(base / name) == digest, f"Generated artifact hash mismatch: {name}"
        )
    # Check canonical receipt even if a caller requests a fresh report location.
    for path in {base / "catalog_validation.json", Path(report_path)}:
        if path.exists():
            prior = strict_json(path)
            # A FAIL receipt is diagnostic, not an integrity baseline.
            if prior.get("status") == "PASS":
                for key, value in identity.items():
                    require(
                        prior.get(key) == value,
                        f"Validation report {key} mismatch: {path}",
                    )


def _main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="command", required=True)
    generate = sub.add_parser(
        "generate",
        help="Render family JSON/RDS, projected handles and the global union",
    )
    target = generate.add_mutually_exclusive_group(required=True)
    target.add_argument(
        "--output-dir", type=Path, help="Build a separate tree for review"
    )
    target.add_argument(
        "--in-place",
        action="store_true",
        help="Update derived artifacts in this checkout",
    )
    generate.add_argument(
        "--schema-artifact",
        type=Path,
        default=Path("schema/catalog.schema.json"),
        help="Saved schema path relative to the output root (default: schema/catalog.schema.json)",
    )
    generate.add_argument(
        "--format-metadata",
        action="store_true",
        help="Apply the reviewed additive scientific-format migration and GlobalFWI registration",
    )
    generate.add_argument(
        "--privacy-profiles",
        type=Path,
        help="Apply a reviewed shared profile registry to all Products before generation",
    )
    validate = sub.add_parser(
        "validate", help="Validate current or staged YAML/JSON/RDS artifacts"
    )
    validate.add_argument("--catalog-root", type=Path, default=ROOT)
    validate.add_argument("--native-evidence", action="store_true")
    validate.add_argument("--report", type=Path, required=True)
    gaps = sub.add_parser(
        "gaps", help="Report explicit flags and shared grid readiness"
    )
    gaps.add_argument("--catalog-root", type=Path, default=ROOT)
    gaps.add_argument("--report", type=Path, required=True)
    for command_parser in (validate, gaps):
        command_parser.add_argument("--schema-artifact", type=Path, required=True)
    args = parser.parse_args(argv)
    base = (
        (ROOT if args.in_place else args.output_dir.resolve())
        if args.command == "generate"
        else args.catalog_root.resolve()
    )
    if args.command == "generate":
        require(
            args.in_place or not base.is_relative_to(SOURCES) and base != ROOT,
            "Use --in-place explicitly to regenerate this checkout",
        )
        bundles = load_bundles(SOURCES)
        if args.privacy_profiles:
            apply_privacy_profiles(bundles, load(args.privacy_profiles))
        if args.format_metadata:
            from format_metadata import apply_format_metadata

            apply_format_metadata(bundles)
    else:
        bundles = load_bundles(base / "global_dataset_catalogs")
    united = assemble(bundles)
    schema_artifact = (
        (base / args.schema_artifact).resolve()
        if args.command == "generate"
        else args.schema_artifact.resolve()
    )
    if args.command == "generate":
        require(
            schema_artifact.is_relative_to(base),
            "Generated schema must be inside the output root",
        )
        require(
            not any(
                schema_artifact.is_relative_to(base / d)
                for d in ("global_dataset_catalogs", "validated_catalog_handles")
            ),
            "Schema artifact cannot overwrite catalog documents",
        )
        require(
            schema_artifact.name
            not in {
                "catalog_build_manifest.json",
                "catalog_validation.json",
                "metadata_gap_report.json",
            },
            "Schema artifact cannot overwrite workflow reports",
        )
        # Preserve the reviewed-intake guard before emitting any files.
        validate_reviewed_intake(bundles)
        schema = json.loads(JsonSchemaGenerator(str(SCHEMA)).serialize())
        Draft201909Validator.check_schema(schema)
        write_json(base / "catalog_validation.json", {"status": "IN_PROGRESS"})
        save_generated_schema(schema_artifact, schema)
    model_result = validate_models(bundles, united, schema_artifact=schema_artifact)
    # All maintained CLI operations enforce the reviewed intake. Generic
    # schema tests may still exercise legacy documents without modern fields.
    model_result.update(validate_reviewed_intake(bundles))
    if args.command == "generate":
        full, handles = (
            base / "global_dataset_catalogs",
            base / "validated_catalog_handles",
        )
        full.mkdir(parents=True, exist_ok=True)
        handles.mkdir(parents=True, exist_ok=True)
        for name, b in bundles.items():
            dest = full / f"{name}.yaml"
            if args.privacy_profiles or args.format_metadata:
                dest.write_text(
                    yaml.safe_dump(b, sort_keys=False, allow_unicode=True, width=100)
                )
            elif dest.resolve() != (SOURCES / dest.name).resolve():
                shutil.copyfile(SOURCES / dest.name, dest)
            write_json(full / f"{name}.json", b)
            (handles / f"{name}.yaml").write_text(
                yaml.safe_dump(
                    handle(b), sort_keys=False, allow_unicode=True, width=100
                )
            )
            if (handles / f"{name}.json").exists():
                write_json(handles / f"{name}.json", handle(b))
        for folder in (full, handles):
            (folder / "global_catalog.yaml").write_text(
                yaml.safe_dump(united, sort_keys=False, allow_unicode=True, width=100)
            )
            write_json(folder / "global_catalog.json", united)
        r_result = r_objects("generate", full)
        require(
            load_bundles(full) == bundles,
            "Generated dataset directory contains unexpected YAML",
        )
        disk_check(base, bundles, united)
        validate_saved_catalogs(base, schema_artifact=schema_artifact)
        build_manifest = {
            **manifest(bundles, united, base),
            "r_objects": r_result,
            **schema_identity(base, schema_artifact),
        }
        write_json(base / "catalog_build_manifest.json", build_manifest)
        # Generation includes every validation check, including retained evidence.
        main(
            [
                "validate",
                "--catalog-root",
                str(base),
                "--schema-artifact",
                str(schema_artifact),
                "--native-evidence",
                "--report",
                str(base / "catalog_validation.json"),
            ]
        )
        write_json(base / "metadata_gap_report.json", metadata_report(bundles, united))
        print(
            json.dumps(
                {
                    "status": "PASS",
                    "output": str(base),
                    **model_result,
                    "global_counts": {c: len(united.get(c, [])) for c in COLLECTIONS},
                }
            )
        )
    elif args.command == "validate":
        strict_result = validate_saved_catalogs(base, schema_artifact=schema_artifact)
        verify_integrity(base, schema_artifact, args.report)
        disk_check(base, bundles, united)
        report = {
            "status": "PASS",
            **schema_identity(base, schema_artifact),
            "strict_json_schema": strict_result,
            **model_result,
            "catalog_root": str(base),
            "global_counts": {c: len(united.get(c, [])) for c in COLLECTIONS},
            "yaml_json_and_projection_parity": True,
            "r_objects": r_objects("validate", base / "global_dataset_catalogs"),
            "metadata": metadata_report(bundles, united),
        }
        if args.native_evidence:
            report["native_evidence"] = native_checks(bundles, united)
        write_json(args.report, report)
        print(
            json.dumps(
                {
                    "status": "PASS",
                    "report": str(args.report),
                    "native_evidence": args.native_evidence,
                }
            )
        )
    else:
        validate_saved_catalogs(base, schema_artifact=schema_artifact)
        verify_integrity(base, schema_artifact, args.report)
        write_json(args.report, metadata_report(bundles, united))
        print(json.dumps({"status": "PASS", "report": str(args.report)}))


def main(argv=None):
    """Run the workflow and replace stale success receipts on failure."""
    argv = list(sys.argv[1:] if argv is None else argv)
    try:
        return _main(argv)
    except Exception as exc:
        report = None
        if "--report" in argv and argv.index("--report") + 1 < len(argv):
            report = Path(argv[argv.index("--report") + 1])
        elif argv and argv[0] == "generate":
            if "--in-place" in argv:
                report = ROOT / "catalog_validation.json"
            elif "--output-dir" in argv and argv.index("--output-dir") + 1 < len(argv):
                base = Path(argv[argv.index("--output-dir") + 1]).resolve()
                if base != ROOT and not base.is_relative_to(SOURCES):
                    report = base / "catalog_validation.json"
        if report is not None:
            write_json(report, {"status": "FAIL", "error": str(exc)})
        raise


if __name__ == "__main__":
    try:
        main()
    except Exception as exc:
        print(f"FAIL: {exc}", file=sys.stderr)
        sys.exit(1)
