"""Run with python3 test_prepare.py. Uses a disposable repository and a local gh stub."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest


SCRIPT = Path(__file__).with_name("prepare.py").resolve()


class PrepareTests(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        self.repo = self.root / "repo"
        self.repo.mkdir()
        self.work = self.root / "review session"
        self.git("init", "-q")
        self.git("config", "user.email", "test@example.org")
        self.git("config", "user.name", "Test")
        self.git("config", "commit.gpgsign", "false")
        (self.repo / "AGENTS.md").write_text("Standards")
        self.git("add", ".")
        self.git("commit", "-qm", "base")
        self.base = self.git("rev-parse", "HEAD")
        self.file = self.repo / "literal [a] file"
        self.stage("first\n")

    def git(self, *args):
        return subprocess.check_output(["git", *args], cwd=self.repo, text=True).strip()

    def stage(self, text):
        self.file.write_text(text)
        self.git("add", "--", self.file.name)

    def prepare(self, *args, status=0):
        result = subprocess.run(
            [sys.executable, SCRIPT, self.work, *args], cwd=self.repo,
            env=dict(os.environ, PATH=str(self.root) + os.pathsep + os.environ["PATH"]),
            capture_output=True, text=True)
        self.assertEqual(status, result.returncode, result.stdout + result.stderr)
        if status == 1:
            return result.stderr
        state = json.loads((self.work / "session.json").read_text())
        return self.work / state["last"]

    def report(self, folder, role, **fields):
        path = self.work / "reports" / folder.name / f"{role}.json"
        brief = (folder / f"{role}.md").read_text()
        self.assertIn(f"Report path: {path}\n", brief)
        report = json.loads(brief.split("Report template: `", 1)[1].split("`", 1)[0])
        self.assertEqual(role, report["axis"])
        self.assertIn(f"Target: {report['target']}\n", brief)
        path.write_text(json.dumps({**report, **fields}))
        return path

    def test_import_pinned_reports_and_reuse_decisions_by_axis(self):
        first = self.prepare("staged", "--spec", "AGENTS.md")
        tree = self.git("write-tree")
        finding = {"category": "defect", "finding": "client:1 leaks data", "evidence": "example input"}
        ref = {"source": "repos/test/repo/contents/client.py", "revision": self.base}
        other = {"source": "https://example.org/manual", "revision": "1.2"}
        self.report(first, "standards", findings=[finding, finding], references=[ref, ref])
        self.report(first, "spec", findings=[finding], references=[ref, other, other])
        self.stage("new index\n")
        self.prepare("--import-reports")
        expected = dict(finding, target=tree, decision="open")
        standards = self.work / "standards.json"
        spec = self.work / "spec.json"
        self.assertEqual({"findings": [expected], "references": [ref]}, json.loads(standards.read_text()))
        self.assertEqual({"findings": [expected], "references": [ref, other]}, json.loads(spec.read_text()))

        fixed = dict(expected, decision="fixed", resolution="The client now rejects this input.",
                     evidence="example input\nThe regression test passed.")
        standards.write_text(json.dumps({"findings": [fixed], "references": [ref]}))
        self.prepare("--import-reports")
        self.assertEqual([fixed], json.loads(standards.read_text())["findings"])
        second = self.prepare()
        brief = (second / "standards.md").read_text()
        for value in ("defect", "fixed", finding["finding"], fixed["resolution"]):
            self.assertIn(value, brief)
        self.assertNotIn(finding["evidence"], brief)
        self.assertNotIn("The regression test passed.", brief)
        self.assertNotIn(fixed["resolution"], (second / "spec.md").read_text())
        self.assertNotIn(fixed["resolution"], (first / "standards.md").read_text())
        history = second / "standards-history.json"
        self.assertIn(str(history), brief)
        self.assertEqual({"findings": [fixed], "references": [ref]}, json.loads(history.read_text()))
        self.report(second, "standards", references=[ref, dict(ref, revision="a" * 40)])
        self.report(second, "spec")
        self.prepare("--import-reports")
        self.assertEqual([ref, dict(ref, revision="a" * 40)], json.loads(standards.read_text())["references"])
        self.assertEqual([ref], json.loads(history.read_text())["references"])
        self.assertEqual([expected], json.loads(spec.read_text())["findings"])

    def test_prior_references_remain_available_without_findings(self):
        first = self.prepare("staged", "--no-spec")
        ref = {"source": "repos/test/repo/contents/client.py", "revision": self.base}
        self.report(first, "standards", references=[ref])
        self.prepare("--import-reports")
        second = self.prepare()
        brief = (second / "standards.md").read_text()
        history = second / "standards-history.json"
        self.assertIn(str(history), brief)
        self.assertNotIn(ref["source"], brief)
        self.assertEqual({"findings": [], "references": [ref]}, json.loads(history.read_text()))
        self.assertFalse((first / history.name).exists())
        self.assertFalse((second / "spec-history.json").exists())

    def test_import_requires_valid_reports_for_the_entire_round(self):
        folder = self.prepare("staged", "--spec", "AGENTS.md")
        finding = {"category": "suggestion", "finding": "example", "evidence": "original evidence"}
        self.report(folder, "standards", findings=[finding])
        files = [self.work / name for name in ("standards.json", "spec.json", "session.json")]
        before = [path.read_bytes() for path in files]
        self.assertIn("spec.json", self.prepare("--import-reports", status=1))
        invalid = [
            {"target": self.base}, {"axis": "standards"}, {"findings": {}},
            {"findings": [dict(finding, decision="accepted")]},
            {"findings": [dict(finding, evidence=" ")]},
            {"findings": [dict(finding, category="other")]},
            {"references": ["not a reference"]},
            {"references": [{"source": "repos/test/repo/contents/file", "revision": "main"}]},
            {"references": [{"source": "repos/test/repo/contents/../file", "revision": self.base}]},
            {"references": [{"source": "https://github.com/test/repo/blob/main/file", "revision": "main"}]},
            {"references": [{"source": "https://example.org/doc", "revision": ""}]},
            {"references": [{"source": "https:///doc", "revision": "v1"}]},
            {"references": [{"source": "http://example.org", "revision": "v1"}]},
        ]
        for fields in invalid:
            with self.subTest(fields=fields):
                self.report(folder, "spec", **fields)
                error = self.prepare("--import-reports", status=1)
                self.assertNotIn("Traceback", error)
                self.assertIn("spec.json", error)
                self.assertEqual(before, [path.read_bytes() for path in files])

    def test_import_committed_standards_only_and_ignore_previous_round(self):
        self.git("commit", "-qm", "change")
        folder = self.prepare("committed", self.base, "--no-spec")
        finding = {"category": "violation", "finding": "example", "evidence": "rule"}
        self.report(folder, "standards", findings=[finding])
        self.prepare("--import-reports")
        record = json.loads((self.work / "standards.json").read_text())
        self.assertEqual(self.git("rev-parse", "HEAD"), record["findings"][0]["target"])
        self.assertFalse((self.work / "spec.json").exists())
        second = self.prepare()
        self.assertIn(second.name, self.prepare("--import-reports", status=1))
        self.report(second, "standards")
        self.prepare("--import-reports")
        self.assertEqual(record, json.loads((self.work / "standards.json").read_text()))

    def test_literal_scope_and_isolated_decisions(self):
        (self.repo / "unrelated").write_text("not staged")
        spec = self.root / "ticket.md"
        spec.write_text("Only for Spec")
        first = self.prepare("staged", "HEAD", "--spec", spec, "--", self.file.name)
        tree = self.git("write-tree")
        self.assertIn(tree, (first / "spec.md").read_text())
        self.assertIn("ready " + self.base, (first / "pin.txt").read_text())
        self.assertIn("verify " + self.base, (first / "pin.txt").read_text())
        self.assertIn("unrelated", (first / "pin.txt").read_text())
        ledger = {"findings": [{"target": tree, "category": "defect", "finding": "example",
                                "decision": "fixed", "evidence": "Spec evidence"}],
                  "references": [{"source": "repos/test/repo/contents/protocol.md", "revision": self.base}]}
        (self.work / "spec.json").write_text(json.dumps(ledger))
        self.stage("changed\n")
        second = self.prepare()
        self.assertNotEqual(first, second)
        standards = (second / "standards.md").read_text()
        spec = (second / "spec.md").read_text()
        self.assertIn("AGENTS.md", standards)
        self.assertIn("smells.md", standards)
        self.assertNotIn("Spec evidence", standards)
        self.assertNotIn("protocol.md", standards)
        self.assertIn("example", spec)
        self.assertNotIn("Spec evidence", spec)
        self.assertNotIn("protocol.md", spec)
        snapshot = second / "spec-history.json"
        self.assertIn(str(snapshot), spec)
        self.assertNotIn(str(snapshot), standards)
        self.assertEqual(ledger, json.loads(snapshot.read_text()))
        self.assertNotIn("Spec evidence", (first / "spec.md").read_text())
        self.assertIn("literal", spec)
        self.assertEqual("literal [a] file", self.git("diff", "--cached", "--name-only"))
        ledger["references"][0]["revision"] = "main"
        (self.work / "spec.json").write_text(json.dumps(ledger))
        self.assertIn("SHA", self.prepare(status=1))

    def test_committed_frozen_base_and_empty_diff(self):
        self.assertIn("Empty review diff", self.prepare("committed", "HEAD", "--no-spec", status=1))
        self.git("commit", "-qm", "first change")
        first = self.prepare("committed", self.base, "--no-spec")
        self.assertFalse((first / "spec.md").exists())
        self.stage("another\n")
        self.git("commit", "-qm", "second change")
        second = self.prepare()
        standards = (second / "standards.md").read_text()
        self.assertIn(self.base + "..." + self.git("rev-parse", "HEAD"), standards)
        for message in ["first change", "second change"]:
            self.assertIn(message, standards)
        self.assertNotIn(" ready ", (second / "pin.txt").read_text())

    def test_staged_path_with_no_commits_since_base(self):
        self.git("commit", "--allow-empty", "-qm", "unrelated", "--only")
        folder = self.prepare("staged", self.base, "--no-spec", "--", self.file.name)
        self.assertIn("Commits:\n(none)", (folder / "standards.md").read_text())
        self.assertNotIn(" ready ", (folder / "pin.txt").read_text())

    def test_restricted_commit_keeps_unrelated_staged_changes(self):
        (self.repo / "other").write_text("unrelated\n")
        self.git("add", "other")
        folder = self.prepare("staged", self.base, "--no-spec", "--", self.file.name)
        lines = (folder / "pin.txt").read_text().splitlines()
        ready, verify = [line for line in lines if line.startswith(" bash ")]
        subprocess.check_output(["bash", "-c", ready], cwd=self.repo)
        self.git("--literal-pathspecs", "commit", "--only", "-qm", "reviewed", "--", self.file.name)
        subprocess.check_output(["bash", "-c", verify], cwd=self.repo)
        self.assertEqual("other", self.git("diff", "--cached", "--name-only"))

    def test_whitespace_is_reported(self):
        self.stage("trailing \n")
        folder = self.prepare("staged", self.base, "--no-spec", status=2)
        self.assertIn("trailing whitespace", (folder / "standards.md").read_text())

    def test_pinned_sources_and_external_snapshots(self):
        source = self.repo / "AGENTS.md"
        source.write_text("unreviewed edit")
        extra = self.root / "external.md"
        extra.write_text("first requirement")
        first = self.prepare("staged", "--spec", source, "--spec", extra)
        tree = self.git("write-tree")
        self.assertIn(f"git show {tree}:AGENTS.md", (first / "spec.md").read_text())
        self.assertEqual("first requirement", (first / "spec-2.md").read_text())
        extra.write_text("new requirement")
        second = self.prepare()
        self.assertEqual("new requirement", (second / "spec-2.md").read_text())
        self.assertEqual("first requirement", (first / "spec-2.md").read_text())
        self.assertEqual("unreviewed edit", source.read_text())

    def test_malformed_decisions_do_not_replace_the_last_brief(self):
        first = self.prepare("staged", "--no-spec")
        finding = {"target": "HEAD", "finding": "example", "evidence": "test",
                   "category": "defect", "decision": "open"}
        record = {"findings": [finding], "references": []}
        for field, invalid in [("target", "HEAD"), ("category", "preference"),
                                ("decision", "ignored"), ("evidence", " "), ("resolution", [])]:
            with self.subTest(field=field):
                good = dict(finding, target=self.git("write-tree"))
                record["findings"] = [{**good, field: invalid}]
                (self.work / "standards.json").write_text(json.dumps(record))
                self.assertIn("Invalid finding", self.prepare(status=1))
                self.assertEqual(first.name, json.loads((self.work / "session.json").read_text())["last"])

    def test_issue_snapshots_refresh_independently(self):
        gh = self.root / "gh"
        gh.write_text("""#!/bin/sh
set -eu
echo "$@" >> ../calls
stamp=$(cat "../time-$3")
if [ "$7" = updatedAt ]; then echo "$stamp"; exit 0; fi
printf '{"url":"https://github.com/x/y/issues/%s","title":"test","body":"","comments":["%s"],"updatedAt":"%s"}' "$3" "$stamp" "$stamp"
""")
        gh.chmod(0o700)
        for issue in [10, 6]:
            (self.root / f"time-{issue}").write_text("original")
        first = self.prepare("staged", self.base, "--issue", "x/y#10", "--issue", "x/y#6")
        (self.root / "time-6").write_text("changed")
        second = self.prepare()
        calls = (self.root / "calls").read_text().splitlines()
        self.assertEqual(5, len(calls))
        self.assertIn("view 6 --repo x/y --json url,title,body,comments,updatedAt", calls[-1])
        self.assertEqual(["original"], json.loads((first / "issue-2.json").read_text())["comments"])
        self.assertEqual(["changed"], json.loads((second / "issue-2.json").read_text())["comments"])
        (self.root / "time-10").unlink()
        self.prepare(status=1)
        self.assertEqual(second.name, json.loads((self.work / "session.json").read_text())["last"])


if __name__ == "__main__":
    unittest.main()
