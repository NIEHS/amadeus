"""Trusted GitHub event policy; source PRs only ever request read-only validation."""

from __future__ import annotations
import json
import os
from pathlib import Path
import re

from sync import SOURCE_REPOSITORY, SyncError, require

EVENT_TYPE = "schema-catalogs-changed"
DEFAULT_SOURCE_BRANCH = "validated_global_dataset_catalogs"


def safe_ref(ref):
    require(
        isinstance(ref, str)
        and re.fullmatch("[A-Za-z0-9][A-Za-z0-9_./-]*", ref)
        and ".." not in ref
        and "//" not in ref
        and not ref.endswith(("/", ".lock")),
        "Unsafe source ref",
    )
    return ref


def plan(
    event_name,
    event,
    source_repository=SOURCE_REPOSITORY,
    source_branch=DEFAULT_SOURCE_BRANCH,
):
    safe_ref(source_branch)
    selected, publish = source_branch, False
    if event_name == "repository_dispatch":
        require(
            event.get("action") == EVENT_TYPE, "Unexpected repository dispatch type"
        )
        payload = event.get("client_payload", {})
        require(
            payload.get("source_repository") == source_repository,
            "Unexpected source repository in dispatch",
        )
        require(
            payload.get("source_branch") == source_branch,
            "Dispatch is not for the configured publication branch",
        )
        require(
            isinstance(payload.get("source_sha"), str)
            and re.fullmatch("[0-9a-f]{40}", payload["source_sha"]),
            "Dispatch requires an immutable source SHA",
        )
        source_event = payload.get("source_event")
        if source_event == "push":
            # Always retrieve the latest configured branch, including when an
            # older notification arrives after a newer one.
            publish = True
        elif source_event == "pull_request":
            require(
                type(payload.get("pull_request_number")) is int
                and payload["pull_request_number"] > 0,
                "Source PR notification needs a positive PR number",
            )
            selected = payload["source_sha"]
        else:
            raise SyncError("Unsupported source event")
    elif event_name == "workflow_dispatch":
        inputs = event.get("inputs", {})
        selected = safe_ref(inputs.get("source_ref") or source_branch)
        publish = inputs.get("publish", False) in (True, "true")
        require(
            not publish or selected in (source_branch, "refs/heads/" + source_branch),
            "Publication is restricted to the configured source branch; historical refs are validation-only",
        )
    elif event_name == "push":
        default = event.get("repository", {}).get("default_branch", "main")
        publish = event.get("ref") == "refs/heads/" + default
    elif event_name != "pull_request":
        raise SyncError("Unsupported workflow event")
    return {
        "source_repository": source_repository,
        "source_ref": selected,
        "source_branch": source_branch,
        "publish": "true" if publish else "false",
    }


def main():
    event = json.loads(Path(os.environ["GITHUB_EVENT_PATH"]).read_text())
    result = plan(
        os.environ["GITHUB_EVENT_NAME"],
        event,
        os.getenv("CATALOG_SOURCE_REPOSITORY", SOURCE_REPOSITORY),
        os.getenv("CATALOG_SOURCE_BRANCH", DEFAULT_SOURCE_BRANCH),
    )
    with Path(os.environ["GITHUB_OUTPUT"]).open("a") as output:
        for key, value in result.items():
            # Repository names also enter GitHub outputs; reject newline syntax.
            require("\n" not in value and "\r" not in value, "Invalid workflow output")
            output.write(f"{key}={value}\n")
    print(json.dumps(result))


if __name__ == "__main__":
    main()
