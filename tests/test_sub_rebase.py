"""Run with SUB_REBASE set to a command to test another implementation."""

import os
from pathlib import Path
import shlex
import subprocess
import tempfile
import unittest


COMMAND = shlex.split(os.environ.get(
    "SUB_REBASE",
    f"bash {shlex.quote(str(Path(__file__).resolve().parents[1] / 'sub-rebase.sh'))}",
))


class SubRebaseTest(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.repo = Path(directory.name)
        self.git("init", "-b", "main")
        self.git("config", "user.name", "Sub-rebase test")
        self.git("config", "user.email", "test@example.com")
        self.git("config", "commit.gpgsign", "false")
        self.git("config", "core.hooksPath", str(self.repo / "no-hooks"))
        self.commit("shared", "initial\n")
        self.initial = self.git("rev-parse", "HEAD")
        self.git("branch", "topic")
        self.first = self.commit("shared", "upstream\n")
        # A second overlapping commit makes the shell version rebase in steps.
        self.commit("shared", "later\n")
        self.commit("other", "unrelated\n")
        self.git("checkout", "topic")

    def git(self, *args):
        return subprocess.check_output(
            ["git", *args], cwd=self.repo, stderr=subprocess.PIPE, text=True,
        ).strip()

    def commit(self, path, contents, message=None):
        (self.repo / path).write_text(contents)
        self.git("add", path)
        self.git("commit", "-m", message or contents.strip())
        return self.git("rev-parse", "HEAD")

    def rebase(self):
        result = subprocess.run(
            [*COMMAND, "main"], cwd=self.repo, capture_output=True, text=True,
            env={**os.environ, "GIT_EDITOR": "true", "GIT_SEQUENCE_EDITOR": "true"},
            timeout=30,
        )
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        return result.stdout

    def test_stops_when_all_commits_disappear(self):
        self.commit("shared", "upstream\n", "Topic copy of upstream change")
        output = self.rebase()
        self.assertIn("Rebasing over", output)
        self.assertIn("no branch commits remain", output)
        self.assertEqual(self.git("rev-parse", "HEAD"), self.first)

    def test_continues_when_a_commit_remains(self):
        self.commit("shared", "upstream\n", "Topic copy of upstream change")
        self.commit("topic-only", "keep me\n")
        self.rebase()
        self.git("merge-base", "--is-ancestor", "main", "HEAD")
        self.assertEqual(self.git("rev-list", "--count", "main..HEAD"), "1")
        self.assertEqual((self.repo / "topic-only").read_text(), "keep me\n")

    def test_stops_when_no_commits_exist_initially(self):
        self.assertIn("no branch commits remain", self.rebase())
        self.assertEqual(self.git("rev-parse", "HEAD"), self.initial)


if __name__ == "__main__":
    unittest.main()
