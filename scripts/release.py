"""Check and run releases. Use it through the Pixi tasks."""

import argparse
import json
import re
import shutil
import subprocess
import sys
import tarfile
import tomllib
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
DIST = ROOT / "dist"

WORKFLOW = "packages.yml"
PYTHONS = ["311", "312", "313", "314", "315"]
WHEEL_PLATFORMS = {
    "linux-64": r"manylinux.*_x86_64\.whl$",
    "win-64": r"win_amd64\.whl$",
    "osx-arm64": r"macosx_.*_arm64\.whl$",
    "osx-64": r"macosx_.*_x86_64\.whl$",
}
# A missing package for this platform does not stop a release.
BEST_EFFORT = "osx-64"

# Blank line, list item, heading, quote, or table row in Markdown
NEW_BLOCK = re.compile(r"\s*($|[-*+]\s|\d+[.)]\s|#+\s|[>|]|-{3,}|={3,})")


class ReleaseError(Exception):
    """A release must not start or continue."""


def read_config() -> dict:
    """Return the content of `pyproject.toml`."""
    return tomllib.loads((ROOT / "pyproject.toml").read_text(encoding="utf-8"))


def run(*args: str) -> None:
    """Run a command and stop the release if it fails."""
    print(f"\n==> {' '.join(args)}", flush=True)
    if subprocess.run(args, cwd=ROOT).returncode:
        raise ReleaseError(f"failed: {' '.join(args)}")


def output(*args: str) -> str:
    """Return the output of a command and stop the release if it fails."""
    result = subprocess.run(args, cwd=ROOT, capture_output=True, encoding="utf-8")
    if result.returncode:
        raise ReleaseError(result.stderr.strip())
    return result.stdout.strip()


def git(*args: str) -> str:
    """Return the output of a Git command."""
    return output("git", *args)


def check_clean() -> None:
    """Refuse uncommitted or untracked files."""
    if changes := git("status", "--porcelain"):
        raise ReleaseError(f"the working tree is not clean:\n{changes}")


def check_untagged(tag: str) -> None:
    """Refuse a version that was already released."""
    if git("tag", "--list", tag):
        raise ReleaseError(
            f"{tag} already exists. Bump the version, or repeat a failed upload "
            "of the unchanged source with the upload tasks."
        )


def check_tagged(tag: str) -> None:
    """Refuse a source that is not exactly the tagged one."""
    check_clean()
    if not git("tag", "--list", tag):
        raise ReleaseError(f"{tag} does not exist. Start with `pixi run release`.")
    if git("rev-parse", "HEAD") != git("rev-parse", f"{tag}^{{commit}}"):
        raise ReleaseError(f"the current commit is not {tag}. Check out the tag first.")


def changelog_sections() -> list[tuple[str, str]]:
    """Return the versions in the changelog with their changes."""
    path = ROOT / "CHANGELOG.md"
    text = path.read_text(encoding="utf-8") if path.is_file() else ""
    _, *parts = re.split(r"^## +(.+?) *$", text, flags=re.MULTILINE)
    changes = [part.strip() for part in parts[1::2]]
    return list(zip(parts[::2], changes, strict=True))


def check_changelog(version: str) -> None:
    """Refuse a changelog that does not start with the changes in this version."""
    sections = changelog_sections()
    if not sections or sections[0][0] != version or not sections[0][1]:
        raise ReleaseError(
            f"CHANGELOG.md must start with a section `## {version}` "
            "that describes the changes"
        )


def join_lines(text: str) -> str:
    """Join the wrapped lines of a Markdown text, except in code blocks."""
    lines = []
    is_code = can_continue = False
    for line in text.splitlines():
        is_fence = line.lstrip().startswith(("```", "~~~"))
        if can_continue and not is_fence and not NEW_BLOCK.match(line):
            lines[-1] += f" {line.strip()}"
            continue
        lines.append(line)
        is_code ^= is_fence
        is_heading = line.startswith("#")
        can_continue = bool(line.strip()) and not (is_code or is_fence or is_heading)
    return "\n".join(lines)


def release_notes(version: str) -> str:
    """Return the changes in this version for GitHub, which shows each line break."""
    changes = dict(changelog_sections()).get(version)
    if not changes:
        raise ReleaseError(f"CHANGELOG.md has no changes for version {version}")
    return join_lines(changes)


def check_release(tag: str) -> int:
    """Run all checks that must pass before a release and return the CI run."""
    check_clean()
    check_untagged(tag)
    check_changelog(tag.removeprefix("v"))
    run("pixi", "lock", "--check")
    commit = git("rev-parse", "HEAD")
    check_main(commit)
    return find_run(commit)


def check_main(commit: str) -> None:
    """Refuse a commit that is not the newest one of `main` on GitHub."""
    path = f"repos/{github_repository()}/commits/main"
    if output("gh", "api", path, "--jq", ".sha") != commit:
        raise ReleaseError(f"{commit} is not the newest commit of `main` on GitHub")


def find_run(commit: str) -> int:
    """Return the newest successful run started by hand for a commit."""
    text = output(
        *("gh", "run", "list", "--repo", github_repository()),
        *("--workflow", WORKFLOW, "--commit", commit, "--status", "success"),
        # For a pull request, GitHub builds a merge with `main`, not this commit.
        *("--event", "workflow_dispatch"),
        *("--json", "databaseId,headSha"),
    )
    for found in json.loads(text):
        if found["headSha"] == commit:
            return found["databaseId"]
    raise ReleaseError(f"no successful run of {WORKFLOW} for the commit {commit}")


def library_names(package: Path) -> list[str]:
    """Return the names of the compiled libraries in a wheel or conda package."""
    with zipfile.ZipFile(package) as archive:
        names = archive.namelist()
        if package.suffix == ".conda":
            name = next(n for n in names if n.startswith("pkg-"))
            # Python can read this compression since version 3.14.
            with tarfile.open(fileobj=archive.open(name), mode="r|zst") as files:
                names = files.getnames()
    names = [name.rsplit("/", 1)[-1] for name in names]
    return [name for name in names if name.startswith("w2_fortran.")]


def find_package(directory: Path, kind: str, platform: str, python: str) -> Path | None:
    """Return the wheel or conda package for a platform and Python version."""
    if kind == "wheel":
        pattern = f"*-cp{python}-cp{python}-*.whl"
        found = [
            path
            for path in directory.rglob(pattern)
            if re.search(WHEEL_PLATFORMS[platform], path.name)
        ]
    else:
        found = [
            path
            for path in directory.rglob(f"*-py{python}*.conda")
            if path.parent.name == platform
        ]
    if len(found) > 1:
        raise ReleaseError(f"more than one {kind} for {platform} and py{python}")
    return found[0] if found else None


def check_packages(directory: Path, version: str) -> list[str]:
    """Refuse wrong or missing packages and return warnings about optional ones."""
    paths = [p for p in directory.rglob("libpitlakq-*") if p.is_file()]
    for path in paths:
        prefixes = (f"libpitlakq-{version}-", f"libpitlakq-{version}.tar")
        if not path.name.startswith(prefixes):
            raise ReleaseError(f"{path.name} is not version {version}")
    if not any(path.name.endswith(".tar.gz") for path in paths):
        raise ReleaseError("there is no source archive")
    warnings, missing = [], []
    for kind in ("wheel", "conda package"):
        for platform in WHEEL_PLATFORMS:
            for python in PYTHONS:
                path = find_package(directory, kind, platform, python)
                if not path:
                    text = f"no {kind} for {platform} and Python 3.{python[1:]}"
                    (warnings if platform == BEST_EFFORT else missing).append(text)
                    continue
                libraries = library_names(path)
                tag = f"cp{python}-" if platform == "win-64" else f"cpython-{python}-"
                if len(libraries) != 1 or f".{tag}" not in libraries[0]:
                    raise ReleaseError(f"{path.name} contains {libraries}")
    if missing:
        raise ReleaseError("\n".join(missing))
    return warnings


def github_repository() -> str:
    """Return owner and name of the GitHub repository that is the remote `origin`."""
    # The URL can contain a token, so never show it.
    url = git("remote", "get-url", "origin")
    pattern = r"github\.com[:/](?:\d+/)?([^/]+/[^/]+?)(?:\.git)?/?"
    if not (match := re.search(f"{pattern}$", url)):
        raise ReleaseError("the Git remote `origin` is not a repository on GitHub")
    return match[1]


def github_release(config: dict) -> None:
    """Publish the release on GitHub, unless it already is there."""
    name, version = config["project"]["name"], config["project"]["version"]
    tag = f"v{version}"
    options = ["--repo", github_repository()]
    listing = ["--limit", "1000", "--json", "tagName", "--jq", ".[].tagName"]
    if tag in output("gh", "release", "list", *options, *listing).splitlines():
        print(f"{tag} is already on GitHub.")
        return
    # Without `--verify-tag`, `gh` creates a missing tag.
    options += ["--verify-tag", "--title", f"{name} {version}"]
    if re.search(r"(a|b|rc|dev)\d", version):
        options.append("--prerelease")
    run("gh", "release", "create", tag, *options, "--notes", release_notes(version))


def upload(kind: str) -> None:
    """Upload the downloaded packages. Files that are already there are skipped."""
    if kind == "pypi":
        names = [*DIST.rglob("*.whl"), *DIST.rglob("*.tar.gz")]
        command = ["uv", "publish", "--check-url", "https://pypi.org/simple/"]
    else:
        names = [*DIST.rglob("*.conda")]
        command = ["rattler-build", "upload", "anaconda", "--owner", "hydrocomputing"]
        command.append("--skip-existing")
    if not names:
        raise ReleaseError(f"no packages in {DIST}")
    run(*command, *map(str, sorted(names)))


def release(version: str) -> None:
    """Check, download, tag and upload the packages built by GitHub Actions."""
    tag = f"v{version}"
    run_id = check_release(tag)
    # `gh` does not overwrite files, and old packages must not be uploaded.
    shutil.rmtree(DIST, ignore_errors=True)
    options = ["--repo", github_repository(), "--dir", str(DIST)]
    run("gh", "run", "download", str(run_id), *options)
    for warning in check_packages(DIST, version):
        print(f"Warning: {warning}")
    git("tag", "--annotate", tag, "--message", f"Release {version}")
    last_steps = f"git push origin {tag}\n    pixi run github-release"
    try:
        upload("pypi")
        upload("conda")
    except ReleaseError as error:
        raise ReleaseError(
            f"{error}\n{tag} exists, but only locally. Do not start `release` again. "
            "Continue with these commands:\n    pixi run upload-pypi\n"
            f"    pixi run upload-conda\n    {last_steps}"
        ) from error
    print(f"\nReleased {tag}. Continue with these commands:\n    {last_steps}")


def main() -> None:
    """Run the command given on the command line."""
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True)
    for name in ["check", "github-release", "release", "upload-conda", "upload-pypi"]:
        commands.add_parser(name)
    commands.add_parser("check-packages").add_argument("directory", type=Path)
    arguments = parser.parse_args()
    command = arguments.command
    config = read_config()
    version = config["project"]["version"]
    tag = f"v{version}"
    try:
        if command == "check":
            check_release(tag)
        elif command == "check-packages":
            for warning in check_packages(arguments.directory, version):
                print(f"::warning::{warning}")
        elif command == "github-release":
            check_tagged(tag)
            github_release(config)
        elif command.startswith("upload-"):
            check_tagged(tag)
            check_packages(DIST, version)
            upload(command.removeprefix("upload-"))
        else:
            release(version)
    except ReleaseError as error:
        sys.exit(f"Release stopped: {error}")


if __name__ == "__main__":
    main()
