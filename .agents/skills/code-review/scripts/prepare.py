"""Prepare independent review briefs. Run again with just SESSION to refresh."""
import argparse
import json
import os
from pathlib import Path
import re
import shlex
import subprocess
import sys
import tempfile
from urllib.parse import urlsplit


SKILL = Path(__file__).resolve().parents[1]
DEFAULTS = ["AGENTS.md", "CLAUDE.md", "CODING_STANDARDS.md", "CONTRIBUTING.md", ".editorconfig"]
REPO = r"[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+"


def load(path):
    return json.loads(path.read_text(encoding="utf-8"))


def save(path, data):
    temp = path.with_name(f".{path.name}.tmp")
    temp.write_text(json.dumps(data, indent=2, ensure_ascii=False) + "\n", encoding="utf-8")
    temp.replace(path)


def run(*args):
    return subprocess.check_output(args, text=True, encoding="utf-8").strip()


def settings(argv):
    parser = argparse.ArgumentParser(description=__doc__, epilog="Append -- PATH ... for a literal path restriction.")
    parser.add_argument("session", type=Path, help="dedicated directory outside the repository")
    parser.add_argument("mode", nargs="?", choices=["staged", "committed"])
    parser.add_argument("base", nargs="?", help="starting commit; defaults to HEAD for staged reviews")
    parser.add_argument("--issue", action="append", default=[], metavar="OWNER/REPO#NUMBER")
    parser.add_argument("--spec", action="append", default=[], metavar="FILE")
    parser.add_argument("--standard", action="append", default=[], metavar="FILE")
    parser.add_argument("--no-spec", action="store_true", help="user confirmed there is no spec")
    parser.add_argument("--import-reports", action="store_true", help="import reports from the latest prepared round")
    split = argv.index("--") if "--" in argv else len(argv)
    args = vars(parser.parse_args(argv[:split]))
    importing = args.pop("import_reports")
    directory = args.pop("session").resolve()
    repo = Path(run("git", "rev-parse", "--show-toplevel")).resolve()
    if repo != Path.cwd() or directory == repo or repo in directory.parents:
        raise ValueError("Run from the repository root with a session directory outside the repository.")
    if (directory / "session.json").exists():
        if len(argv) != (2 if importing else 1):
            raise ValueError("Reuse a session with SESSION [--import-reports], or start a new one.")
        state = load(directory / "session.json")
        if state["repo"] != str(repo):
            raise ValueError("Session belongs to another repository.")
        return directory, state, importing
    if importing:
        raise ValueError("Prepare a review before importing reports.")
    if directory.exists() and any(directory.iterdir()):
        raise ValueError("Choose an empty session directory.")
    if not args["mode"] or (args["mode"] == "committed" and not args["base"]):
        raise ValueError("Start with SESSION staged [BASE] or SESSION committed BASE.")
    if bool(args["issue"] or args["spec"]) == args["no_spec"]:
        raise ValueError("Supply --issue and/or --spec, or explicitly select --no-spec.")
    args["paths"] = argv[split + 1:]
    if split < len(argv) and not args["paths"]:
        raise ValueError("Supply at least one path after --.")
    args["repo"] = str(repo)
    return directory, args, False


def pin(state):
    # Keep review.sh authoritative for literal paths, merge bases, whitespace and commit gates.
    command = ["bash", SKILL / "scripts/review.sh", state["mode"], state["base"] or "HEAD"]
    if state["paths"]:
        command.extend(["--", *state["paths"]])
    result = subprocess.run(command, stdout=subprocess.PIPE, text=True, encoding="utf-8")
    print(result.stdout, end="")
    if result.returncode not in (0, 2):
        raise ValueError("Review preparation stopped at the Git check.")
    header, separator, whitespace = result.stdout.rpartition("\nWhitespace (Standards):\n")
    ids = re.search(r"^Base: (\w+)\nHEAD: (\w+)\nReview target: (\w+)\n", header, re.M)
    if not ids or not separator or "\nReview: " not in header:
        raise ValueError("Incomplete review.sh output.")
    base, head, target = ids.groups()
    state["base"] = base
    review = header.split("\nReview: ", 1)[1]
    diff, commits = review.split("\nCommits:", 1)
    commits = "\n".join(line for line in commits.splitlines() if line and not line.startswith(" bash "))
    context = (f"Base: {base}\nHEAD: {head}\nTarget: {target}\n"
               f"Diff: {diff}\nCommits:\n{commits or '(none)'}\n"
               f"For file context use `git show {target}:<path>`.\n")
    return result, target, context, whitespace


def snapshot(issue, previous):
    if not re.fullmatch(REPO + r"#[1-9]\d*", issue):
        raise ValueError("Expected OWNER/REPO#NUMBER.")
    repo, number = issue.split("#")
    cmd = ["gh", "issue", "view", number, "--repo", repo, "--json"]
    if previous:
        stamp = run(*cmd, "updatedAt", "--jq", ".updatedAt")
        old = load(previous)
        if stamp and stamp == old["updatedAt"]:
            return old
    return json.loads(run(*cmd, "url,title,body,comments,updatedAt"))


def validate_record(record):
    if not isinstance(record, dict) or not all(isinstance(record.get(k), list) for k in ("findings", "references")):
        raise ValueError("Expected findings and references arrays.")
    for item in record["findings"]:
        if (not isinstance(item, dict)
                or not all(isinstance(item.get(key), str) and item[key].strip()
                           for key in ("target", "finding", "evidence"))
                or item.get("category") not in ("defect", "violation", "suggestion")
                or item.get("decision") not in ("open", "fixed", "accepted", "deferred")
                or ("resolution" in item and not isinstance(item["resolution"], str))
                or not re.fullmatch(r"[0-9a-f]{40}([0-9a-f]{24})?", item["target"])):
            raise ValueError(f"Invalid finding: {item}")
    for ref in record["references"]:
        if (not isinstance(ref, dict) or set(ref) != {"source", "revision"}
                or not all(isinstance(v, str) and v.strip() and v.isprintable() for v in ref.values())):
            raise ValueError(f"Invalid reference: {ref}")
        source, rev = ref["source"], ref["revision"]
        if source.startswith("repos/"):
            if (not re.fullmatch("repos/" + REPO + r"/contents/[^?#]+", source)
                    or any(part in ("", ".", "..") for part in source.split("/"))
                    or not re.fullmatch("[0-9a-f]{40}", rev)):
                raise ValueError("GitHub references require a contents path and a full commit SHA.")
        else:
            url = urlsplit(source)
            if (url.scheme != "https" or not url.hostname or url.username is not None or url.port == 0
                    or any(c.isspace() for c in source)):
                raise ValueError("Supply a GitHub contents path or a versioned HTTPS reference.")
            if (url.hostname in ("raw.githubusercontent.com", "api.github.com")
                    or (url.hostname in ("github.com", "www.github.com") and "/blob/" in url.path)):
                raise ValueError("Use repos/OWNER/REPO/contents/PATH and a full commit SHA for GitHub files.")
    return record


def history(stage, folder, axis, record):
    if not record["findings"] and not record["references"]:
        return ""
    # Pin this axis's evidence before the coordinator updates the session again.
    name = f"{axis}-history.json"
    save(stage / name, record)
    lines = ["Prior findings and decisions for this axis:",
             f"For reproduction steps, earlier targets and source revisions, read `{folder / name}`."]
    for item in record["findings"]:
        summary = {k: item[k] for k in ("category", "decision", "finding", "resolution") if k in item}
        lines.append("- " + json.dumps(summary, ensure_ascii=False))
    return "\n".join(lines)


def merge_report(record, report, axis, target):
    if (not isinstance(report, dict) or set(report) != {"axis", "target", "findings", "references"}
            or report["axis"] != axis or report["target"] != target):
        raise ValueError(f"Expected a {axis} report for {target} with findings and references.")
    if not isinstance(report["findings"], list) or any(
            not isinstance(item, dict) or set(item) != {"category", "finding", "evidence"}
            for item in report["findings"]):
        raise ValueError("Each reviewer finding must contain only category, finding and evidence.")
    incoming = validate_record({
        "findings": [dict(item, target=target, decision="open") for item in report["findings"]],
        "references": report["references"],
    })
    # A retry must preserve the coordinator's decision and updated evidence.
    seen = {(f["target"], f["category"], f["finding"]) for f in record["findings"]}
    for item in incoming["findings"]:
        key = (target, item["category"], item["finding"])
        if key not in seen:
            record["findings"].append(item)
            seen.add(key)
    refs = record["references"] + incoming["references"]
    record["references"] = list({(r["source"], r["revision"]): r for r in refs}.values())


def import_reports(directory, state, axes):
    folder = directory / "reports" / state["last"]
    records = {}
    for axis in axes:
        path = directory / f"{axis}.json"
        record = validate_record(load(path))
        report = folder / path.name
        try:
            merge_report(record, load(report), axis, state["target"])
        except ValueError as error:
            raise ValueError(f"{report}: {error}") from None
        records[path] = record
    # Validate every report before replacing either decision file.
    for path, record in records.items():
        save(path, record)
        print(f"Imported {path.stem} for {state['target']}: {path}")


def documents(stage, folder, axis, target, files):
    for i, name in enumerate(files, 1):
        source = Path(os.path.abspath(name))
        try:
            path = source.relative_to(Path.cwd()).as_posix()
        except ValueError:
            if not Path(name).is_absolute():
                raise ValueError(f"Use an absolute path for external documents: {name}") from None
            copy = f"{axis}-{i}.md"
            (stage / copy).write_bytes(source.read_bytes())
            yield str(folder / copy)
            continue
        run("git", "cat-file", "-e", f"{target}:{path}")
        yield shlex.join(["git", "show", f"{target}:{path}"])


def main(argv):
    os.umask(0o077)
    directory, state, importing = settings(argv)
    axes = ["standards"] if state["no_spec"] else ["standards", "spec"]
    if importing:
        return import_reports(directory, state, axes)
    result, target, context, whitespace = pin(state)
    guidance = (SKILL / "references/reviewer.md").read_text(encoding="utf-8")
    common, roles = guidance.split("\n## Standards\n")
    standards, spec = roles.split("\n## Spec\n")
    roles = {"standards": standards, "spec": spec}
    previous = directory / state["last"] if "last" in state else None
    records = {axis: validate_record(load(directory / f"{axis}.json")) if previous else {"findings": [], "references": []}
               for axis in axes}
    issues = [snapshot(issue, previous / f"issue-{i}.json" if previous else None)
              for i, issue in enumerate(state["issue"], 1)]
    defaults = run("git", "ls-tree", "--name-only", target, "--", *DEFAULTS).splitlines()
    directory.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=directory) as tmp:
        folder = directory / f"{target[:12]}-{Path(tmp).name}"
        stage = Path(tmp)
        (stage / "pin.txt").write_text(result.stdout, encoding="utf-8")
        reports = directory / "reports" / folder.name
        for axis in axes:
            if axis == "standards":
                sources = [str(SKILL / "references/smells.md")]
                files = list(dict.fromkeys(defaults + state["standard"]))
                extra = "Whitespace:\n" + (whitespace or "Clean.\n")
            else:
                files, sources, extra = state["spec"], [], ""
                for i, issue in enumerate(issues, 1):
                    name = f"issue-{i}.json"
                    save(stage / name, issue)
                    sources.append(str(folder / name))
            sources.extend(documents(stage, folder, axis, target, files))
            inputs = "\n".join("- " + line for line in sources)
            template = {"axis": axis, "target": target, "findings": [], "references": []}
            prior = history(stage, folder, axis, records[axis])
            brief = (f"# {axis.title()}\n\n{common}\n{roles[axis]}\n{context}"
                     f"Report path: {reports / (axis + '.json')}\n"
                     f"Report template: `{json.dumps(template)}`\n\n{extra}\n"
                     f"Read these sources:\n{inputs}\n\n{prior}\n")
            (stage / f"{axis}.md").write_text(brief, encoding="utf-8")
        reports.mkdir(parents=True)
        stage.rename(folder)
    if not previous:
        for axis, record in records.items():
            save(directory / f"{axis}.json", record)
    state["last"] = folder.name
    state["target"] = target
    save(directory / "session.json", state)
    print(f"Coordinator: {folder / 'pin.txt'}")
    for axis in axes:
        print(f"{axis.title()} reviewer: {folder / (axis + '.md')}")
    return result.returncode


if __name__ == "__main__":
    try:
        sys.exit(main(sys.argv[1:]))
    except (OSError, ValueError, KeyError, subprocess.CalledProcessError) as exc:
        sys.exit(str(exc))
