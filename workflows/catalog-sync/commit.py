"""Commit only the validated inst subtree, with a temporary index and no force push.

Called by the trusted publication job, never by PR validation. Local tests use
throwaway bare remotes; this module is not executed against the user's remote.
"""

from __future__ import annotations
import argparse
import os
from pathlib import Path
import subprocess
import tempfile

from sync import DESTINATION, SyncError, git, require, verify_bundle


def commit_publication(repo, branch, attempts=3):
    repo = Path(repo).resolve(strict=True)
    git(repo, "check-ref-format", "refs/heads/" + branch)
    require(not branch.startswith("-"), "Invalid destination branch")
    verify_bundle(repo / DESTINATION)
    identity = dict(
        os.environ,
        GIT_AUTHOR_NAME="github-actions[bot]",
        GIT_AUTHOR_EMAIL="41898282+github-actions[bot]@users.noreply.github.com",
        GIT_COMMITTER_NAME="github-actions[bot]",
        GIT_COMMITTER_EMAIL="41898282+github-actions[bot]@users.noreply.github.com",
    )
    for attempt in range(attempts):
        git(repo, "fetch", "--no-tags", "origin", "refs/heads/" + branch)
        base = git(repo, "rev-parse", "FETCH_HEAD")
        with tempfile.TemporaryDirectory(prefix="amadeus-catalog-index-") as folder:
            environment = dict(identity, GIT_INDEX_FILE=str(Path(folder) / "index"))
            git(repo, "read-tree", base, env=environment)
            git(repo, "add", "-A", "--", DESTINATION.as_posix(), env=environment)
            tree = git(repo, "write-tree", env=environment)
            if tree == git(repo, "rev-parse", base + "^{tree}"):
                return {"changed": False, "commit": base}
            # Verify again after Git read the publication tree. Exact blob
            # comparison prevents publishing files changed after validation.
            bundle = verify_bundle(repo / DESTINATION)
            paths = [
                p
                for p in git(
                    repo,
                    "ls-tree",
                    "-r",
                    "-z",
                    "--name-only",
                    tree,
                    "--",
                    DESTINATION.as_posix(),
                ).split("\0")
                if p
            ]
            require(
                set(paths) == {str(DESTINATION / name) for name in bundle},
                "Git publication tree inventory mismatch",
            )
            for name, data in bundle.items():
                require(
                    git(
                        repo,
                        "show",
                        f"{tree}:{DESTINATION.as_posix()}/{name}",
                        binary=True,
                    )
                    == data,
                    "Git publication blob differs from validated bytes: " + name,
                )
            commit = git(
                repo,
                "commit-tree",
                tree,
                "-p",
                base,
                "-m",
                "Synchronize validated schema-repository catalogs",
                env=identity,
            )
        process = subprocess.run(
            [
                "git",
                "-C",
                str(repo),
                "push",
                "origin",
                commit + ":refs/heads/" + branch,
            ],
            capture_output=True,
        )
        if process.returncode == 0:
            return {"changed": True, "commit": commit}
        if attempt + 1 == attempts:
            raise SyncError(
                "Catalog push rejected after retries; check Actions write permission and branch protection. No force push was attempted; the previous remote tree is preserved."
            )
    raise AssertionError("Unreachable")


def main():
    import json

    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--amadeus-checkout", type=Path, required=True)
    parser.add_argument("--branch", required=True)
    parser.add_argument("--diagnostics", type=Path, required=True)
    args = parser.parse_args()
    require(
        not args.diagnostics.resolve().is_relative_to(
            (args.amadeus_checkout / "inst").resolve()
        ),
        "Git diagnostics must be outside inst",
    )
    try:
        result = {
            "status": "PASS",
            **commit_publication(args.amadeus_checkout, args.branch),
        }
    except Exception as exc:
        result = {
            "status": "FAIL",
            "phase": "Git publication",
            "branch": args.branch,
            "error": str(exc),
            "expected": "Only validated inst files reach the remote in a non-forced Git update.",
        }
    args.diagnostics.parent.mkdir(parents=True, exist_ok=True)
    args.diagnostics.write_text(json.dumps(result, indent=2) + "\n")
    print(json.dumps(result))
    return 0 if result["status"] == "PASS" else 1


if __name__ == "__main__":
    raise SystemExit(main())
