#!/usr/bin/env python3
"""Summarize Macaulay2 build failures for GitHub Actions.

Run from the build directory after a failed step.  Collects failures from

  * error files left behind by failed examples and tests:
      usr-dist/common/share/doc/Macaulay2/*/example-output/*.errors
      Macaulay2/tests/*/*.errors
      $TMPDIR/M2-*/*.tmp  (package tests)
  * the build log (optional), for doc node and test locations, package-level
    installation errors, compiler errors, ctest failures, and failures whose
    error files aren't available,

then prints one ::error annotation per failure (GitHub shows at most 10
per step) and writes a full report to $GITHUB_STEP_SUMMARY.

usage: summarize-failures.py [--log FILE] [--build-dir DIR] [--workspace DIR]
                             [--tmp-dir DIR]...
"""

import argparse
import glob
import os
import re
import string
import sys
import tempfile

MAX_ANNOTATIONS = 10   # GitHub's limit per step
MAX_REPORTED = 50      # failures shown in the job summary
MAX_SUMMARY = 1000000  # bytes; GitHub rejects job summaries over 1 MiB
MAX_CONTEXT = 15       # transcript lines shown before an error
MAX_MESSAGE = 10       # lines in an error message

M2_ERROR = re.compile(r"^(\S+?):(\d+):(\d+):\(\d+\):\[\d+\]: error: (.*)$")
# also matches errors spliced onto the end of another line by parallel builds
M2_ERROR_ANYWHERE = re.compile(r"(?:^|\s)(\S+?):(\d+):(\d+):\(\d+\):\[\d+\]: error: (.*)$")
CC_ERROR = re.compile(r"^(\S+?):(\d+):(\d+): (?:fatal )?error: (.*)$")
LD_ERROR = re.compile(r"^(?:collect2|ld|clang\S*|g?cc|[gc]\+\+): error: (.*)$")
SUMMARY = re.compile(r"^ -- Summary: \d+ (example|test)\(s\) failed in package (\S+):$")
EXAMPLE_ENTRY = re.compile(r"^ -- (.+?)\s+(\S+\.m2):(\d+):\d+\s*$")
TEST_ENTRY = re.compile(r"^ -- Test #(\d+)\.\s+((\S+):(\d+):\S+?)\s*$")
ERROR_LOG = re.compile(r"^ -- error log: .*?\]: (?:stdio:(\d+):\S+ )?error: (.*)$")
INPUT_CODE = re.compile(r"^ -- input code: (\S+)")
TEST_SOURCE = re.compile(r"^i1 : -- test source: (\S+?):(\d+):\d+", re.M)
FAILED_TESTS = re.compile(r"package\(s\) with failing tests: (.*)$")
CTEST_FAILED = re.compile(r"^\s+\d+ - (\S+) \((.*)\)$")
PKG_HEADER = re.compile(r"^(?::|\[\d+/\d+\]) [Ii]nstalling package (\S+)$")
NINJA_FAILED = re.compile(r"^FAILED: .*CMakeFiles/install-(\S+?) ")
MAKE_FAILED = re.compile(r"^make\S*: \*\*\* \[.*/(\S+?)/\.installed\] Error")
BOUNDARY = re.compile(r"^(?:\[\d+/\d+\] |FAILED: |ninja: |make\S*: |: installing package )")
REPEAT_TESTS = re.compile(r"repeat failed tests with:\s+check\(\{[\d, ]*\}, \"([^\"]+)\"\)\s*$")
EXAMPLES_FAILED = re.compile(r"error\(s\) occurred in running examples for package")

# see toFilename in M2/Macaulay2/m2/files.m2
ESCAPES = {
    "sp": " ", "st": "*", "vb": "|", "lp": "(", "rp": ")", "lt": "<",
    "gt": ">", "am": "&", "at": "@", "eq": "=", "cm": ",", "sh": "#",
    "pl": "+", "do": "$", "pc": "%", "sq": "'", "sl": "/", "co": ":",
    "se": ";", "qu": "?", "dq": '"', "bs": "\\", "us": "_",
}
UNESCAPES = {c: "_" + e for e, c in ESCAPES.items()}


def to_filename(s):
    return "_" + "".join(UNESCAPES.get(c, "__" + c if c in string.ascii_uppercase else c)
                         for c in s)


def from_filename(s):
    s, out, i = s[1:], [], 0
    while i < len(s):
        if s[i] != "_":
            out.append(s[i])
            i += 1
        elif s[i + 1:i + 2] == "_" and i + 2 < len(s):
            out.append(s[i + 2])
            i += 3
        else:
            out.append(ESCAPES.get(s[i + 1:i + 3], s[i:i + 3]))
            i += 3
    return "".join(out)


def error_message(lines, i, m):
    """The error at lines[i] (matched by m) plus its indented continuation lines."""
    msg = [m.group(4)]
    for line in lines[i + 1:i + MAX_MESSAGE]:
        if not line[:1].isspace() or line.startswith(" -- "):
            break
        msg.append(line)
    return msg


def test_line(start, stdio_line):
    # line 1 of a test transcript is the "-- test source:" comment and
    # line 2 is the rest of the source line where the test starts
    return start + stdio_line - 2 if stdio_line else start


class Failure:
    def __init__(self, title, message, path=None, line=None, context=None):
        self.title = title
        self.message = message
        self.path = path
        self.line = line
        self.context = context

    def key(self):
        return (self.title, self.path, self.line, self.message)


class Reporter:
    def __init__(self, workspace, build_dir, tmp_dirs):
        self.workspace = os.path.realpath(workspace)
        self.build_dir = os.path.realpath(build_dir)
        self.tmp_dirs = tmp_dirs
        self.failures = []
        self.seen = set()

    def resolve(self, path):
        """Map a path printed by M2 or a compiler to a tracked file in the repository."""
        # installed copies of packages
        m = re.search(r"/share/Macaulay2/(.*)$", path)
        if m:
            path = "Macaulay2/packages/" + m.group(1)
        elif path.startswith("/"):
            real = os.path.realpath(path)
            if real.startswith(self.workspace + os.sep):
                path = os.path.relpath(real, self.workspace)
        path = re.sub(r"^(?:\.\./|\./)+", "", path.lstrip("/"))
        candidates = [path, os.path.join("M2", path)]
        m = re.search(r"(?:^|/)(Macaulay2/.*)$", path)
        if m:
            candidates.append(os.path.join("M2", m.group(1)))
        for candidate in candidates:
            real = os.path.realpath(os.path.join(self.workspace, candidate))
            if os.path.isfile(real) and not real.startswith(self.build_dir + os.sep):
                return candidate
        return None

    def add(self, failure):
        if failure.key() not in self.seen:
            self.seen.add(failure.key())
            self.failures.append(failure)

    # ----- error files -----

    def parse_transcript(self, text):
        """Return (message, context, error location) from an M2 transcript."""
        lines = text.rstrip("\n").split("\n")
        for i, line in enumerate(lines):
            m = M2_ERROR.match(line)
            if m:
                msg = error_message(lines, i, m)
                context = lines[max(1, i - MAX_CONTEXT):i + len(msg)]
                return "\n".join(msg), "\n".join(context), (m.group(1), int(m.group(2)))
        tail = [l for l in lines[1:] if l.strip()][-MAX_MESSAGE:]
        return tail[-1] if tail else "(no output)", "\n".join(tail), None

    def scan_example_errors(self, examples):
        """Failed examples, from error files; returns the (package, node) pairs found."""
        found = set()
        pattern = os.path.join(self.build_dir, "usr-dist/common/share/doc/Macaulay2",
                               "*", "example-output", "*.errors")
        for fn in sorted(glob.glob(pattern)):
            pkg = fn.split(os.sep)[-3]
            node = from_filename(os.path.basename(fn)[:-len(".errors")])
            with open(fn, errors="replace") as f:
                message, context, _ = self.parse_transcript(f.read())
            path, line = examples.get((pkg, node), (None, None))
            self.add(Failure(f'{pkg}: example "{node}" failed', message,
                             path, line, context))
            found.add((pkg, node))
        return found

    def scan_test_errors(self):
        pattern = os.path.join(self.build_dir, "Macaulay2", "tests", "*", "*.errors")
        for fn in sorted(glob.glob(pattern)):
            with open(fn, errors="replace") as f:
                message, context, loc = self.parse_transcript(f.read())
            name = os.path.relpath(fn, os.path.join(self.build_dir, "Macaulay2"))
            path = self.resolve(loc[0]) if loc else None
            self.add(Failure(f"test {name[:-len('.errors')]}.m2 failed", message,
                             path, loc[1] if path else None, context))

    def scan_package_tests(self):
        """Failed package tests, from M2's temporary files; returns the packages found."""
        files = sorted(set(fn for d in self.tmp_dirs
                           for fn in glob.glob(os.path.join(d, "M2-*", "*.tmp"))))
        pkgs = set()
        for fn in files:
            with open(fn, errors="replace") as f:
                text = f.read()
            m = TEST_SOURCE.search(text)
            if not m:
                continue
            message, context, loc = self.parse_transcript(text)
            path = self.resolve(m.group(1))
            pm = re.search(r"packages/([^/]+?)(?:\.m2|/)", m.group(1))
            pkg = pm.group(1) if pm else "Core"
            pkgs.add(pkg)
            stdio_line = loc[1] if loc and loc[0] == "stdio" else None
            self.add(Failure(f"{pkg}: test failed", message, path,
                             test_line(int(m.group(2)), stdio_line) if path else None,
                             context))
        return pkgs

    # ----- build log -----

    def parse_summaries(self, log):
        """Failed examples and tests listed in the summaries printed by M2."""
        examples, tests, kind, pkg = {}, [], None, None
        for line in log:
            m = SUMMARY.match(line)
            if m:
                kind, pkg = m.groups()
                continue
            m = kind == "example" and EXAMPLE_ENTRY.match(line)
            if m:
                path = self.resolve(m.group(2))
                examples[(pkg, m.group(1))] = (path, int(m.group(3)) if path else None)
                continue
            m = kind == "test" and TEST_ENTRY.match(line)
            if m:
                path = self.resolve(m.group(3))
                tests.append((pkg, m.group(1), m.group(2), path,
                              int(m.group(4)) if path else None))
                continue
            if not line.startswith(" -- warning: "):
                kind = None
        return examples, tests

    def error_logs(self, log):
        """Errors from M2's 'running failed' reports, keyed by the input code location.

        Values are (message, line number in stdio or None)."""
        messages = {}
        for i, line in enumerate(log):
            m = ERROR_LOG.match(line)
            if m:
                for later in log[i + 1:]:
                    m2 = INPUT_CODE.match(later)
                    if m2:
                        messages[m2.group(1)] = (
                            m.group(2), int(m.group(1)) if m.group(1) else None)
                    if m2 or not later.startswith(" -- "):
                        break
        return messages

    def add_log_examples(self, examples, found, messages):
        # example input files are named like /tmp/M2-1234-0/0_superpotential.m2
        by_name = {re.sub(r"^\d+", "", os.path.basename(k).split(".m2")[0]): v[0]
                   for k, v in messages.items()}
        for (pkg, node), (path, line) in examples.items():
            if (pkg, node) not in found:
                message = by_name.get(to_filename(node), "see the build log for details")
                self.add(Failure(f'{pkg}: example "{node}" failed', message, path, line))

    def add_log_tests(self, tests, found, messages):
        """Failed tests from the log, for packages without error files; returns all packages."""
        pkgs = set(found)
        for pkg, num, loc, path, line in tests:
            if pkg not in found:
                message, stdio_line = messages.get(loc, ("see the build log for details", None))
                self.add(Failure(f"{pkg}: test #{num} failed", message, path,
                                 test_line(line, stdio_line) if line else None))
                pkgs.add(pkg)
        return pkgs

    def first_error(self, log, start, stop, step):
        for i in range(start, stop, step):
            if step > 0 and BOUNDARY.match(log[i]):
                return None
            if step < 0 and PKG_HEADER.match(log[i]):
                return None
            if not log[i].startswith(" -- error log:") and M2_ERROR_ANYWHERE.search(log[i]):
                # walk back to the first error line of a contiguous block
                while step < 0 and i > 0 and M2_ERROR.match(log[i - 1]):
                    i -= 1
                return i
        return None

    def install_failure(self, log, i, pkg, example_pkgs, ninja):
        # ninja prints buffered output after FAILED and the command line;
        # make -Otarget and ninja's console pool print it before
        j = self.first_error(log, i + 2, min(len(log), i + 500), 1) if ninja else None
        if j is None:
            j = self.first_error(log, i - 1, max(-1, i - 20000), -1)
        if j is None:
            if pkg not in example_pkgs:
                self.add(Failure(f"{pkg}: installation failed",
                                 "see the build log for details"))
            return
        em = M2_ERROR_ANYWHERE.search(log[j])
        if EXAMPLES_FAILED.search(em.group(4)) and pkg in example_pkgs:
            return
        msg = error_message(log, j, em)
        path = self.resolve(em.group(1))
        # errors inside Core (e.g. installPackage.m2) aren't useful locations
        if path and "/packages/" not in path:
            path = None
        self.add(Failure(f"{pkg}: installation failed", "\n".join(msg),
                         path, int(em.group(2)) if path else None,
                         "\n".join(log[max(0, j - 5):j + len(msg)])))

    def scan_log(self, log, example_pkgs, test_pkgs):
        for i, line in enumerate(log):
            m = NINJA_FAILED.match(line) or MAKE_FAILED.match(line)
            if m:
                self.install_failure(log, i, m.group(1), example_pkgs,
                                     line.startswith("FAILED: "))
                continue
            m = CC_ERROR.match(line)
            if m and not M2_ERROR.match(line):
                path = self.resolve(m.group(1))
                self.add(Failure("compiler error", m.group(4), path,
                                 int(m.group(2)) if path else None,
                                 "\n".join(log[i:i + MAX_CONTEXT])))
                continue
            m = LD_ERROR.match(line)
            if m:
                self.add(Failure("linker error", m.group(1), None, None,
                                 "\n".join(log[max(0, i - MAX_CONTEXT):i + 1])))
                continue
            m = FAILED_TESTS.search(line)
            if m:
                for pkg in m.group(1).split(", "):
                    if pkg not in test_pkgs:
                        self.add(self.check_section(log[:i], pkg))
                continue
            if line == "The following tests FAILED:":
                for later in log[i + 1:]:
                    m = CTEST_FAILED.match(later)
                    if not m:
                        break
                    self.add(Failure(f"ctest: {m.group(1)} failed", m.group(2)))

    def check_section(self, log, pkg):
        """Describe a failure in M2 --check 3 from the package's section of the log."""
        start = next((i + 2 for i in range(len(log) - 1, 0, -1)
                      if log[i - 1] == pkg and re.fullmatch("=+", log[i])), None)
        if start is None:
            return Failure(f"{pkg}: tests failed", "see the build log for details")
        end = next((i - 1 for i in range(start, len(log) - 1)
                    if re.fullmatch("=+", log[i + 1]) and len(log[i + 1]) == len(log[i])),
                   len(log))
        section = [l for l in log[start:end] if l.strip()]
        tests = [m.group(1) for l in section
                 for m in [re.search(r"(check\(\d+, \"[^\"]+\"\))", l)] if m]
        crash = [l.strip() for l in section
                 if re.search(r"error|fault|signal|out of memory|Abort", l, re.I)]
        title = f"{pkg}: tests failed" + (f" during {tests[-1]}" if tests else "")
        return Failure(title, crash[0] if crash else "see the build log for details",
                       context="\n".join(section[-MAX_CONTEXT:]))

    def drop_repeated_tests(self):
        """Drop failures that only report another package's failed tests, e.g.
        an example running check, if those tests are already reported."""
        failed = {f.title.split(":")[0] for f in self.failures
                  if re.match(r"\S+: tests? ", f.title)}
        self.failures = [
            f for f in self.failures
            if not ((m := REPEAT_TESTS.match(f.message)) and m.group(1) in failed)]

    # ----- output -----

    def annotate(self):
        def escape(s, prop=False):
            s = s.replace("%", "%25").replace("\r", "%0D").replace("\n", "%0A")
            return s.replace(":", "%3A").replace(",", "%2C") if prop else s

        shown = self.failures
        if len(shown) > MAX_ANNOTATIONS:
            shown = shown[:MAX_ANNOTATIONS - 1]
        for f in shown:
            props = [f"title={escape(f.title, True)}"]
            if f.path:
                props.insert(0, f"file={escape(f.path, True)}")
                if f.line:
                    props.insert(1, f"line={f.line}")
            print(f"::error {','.join(props)}::{escape(f.message)}")
        if len(shown) < len(self.failures):
            print(f"::error title=More failures::{len(self.failures) - len(shown)}"
                  " more failure(s); see the job summary")

    def summary(self, log):
        server = os.environ.get("GITHUB_SERVER_URL", "https://github.com")
        repo = os.environ.get("GITHUB_REPOSITORY")
        sha = os.environ.get("GITHUB_SHA")
        if self.failures:
            out = [f"## {len(self.failures)} failure(s)\n"]
        elif log:
            out = ["## Build failed\n\nNo recognized failures; end of the build log:\n",
                   "~~~~\n" + "\n".join(log[-40:]) + "\n~~~~\n"]
        else:
            out = ["## Build failed\n\nThe failure happened before the build started;"
                   " see the job log.\n"]
        for f in self.failures[:MAX_REPORTED]:
            out.append(f"### {f.title}\n")
            if f.path:
                loc = f"{f.path}:{f.line}" if f.line else f.path
                if repo and sha:
                    url = f"{server}/{repo}/blob/{sha}/{f.path}"
                    out.append(f"[`{loc}`]({url}{'#L%d' % f.line if f.line else ''})\n")
                else:
                    out.append(f"`{loc}`\n")
            out.append(f"~~~~\n{f.context or f.message}\n~~~~\n")
        if len(self.failures) > MAX_REPORTED:
            out.append(f"... and {len(self.failures) - MAX_REPORTED} more; see the job log.\n")
        text = "\n".join(out)
        if len(text.encode()) > MAX_SUMMARY:
            text = text.encode()[:MAX_SUMMARY].decode(errors="ignore")
            text += "\n~~~~\n\n(truncated; see the job log)\n"
        return text


def main():
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("--log", help="build log (combined stdout and stderr)")
    parser.add_argument("--build-dir", default=".")
    parser.add_argument("--workspace", default=os.environ.get("GITHUB_WORKSPACE"))
    parser.add_argument("--tmp-dir", action="append",
                        help="where M2 keeps temporary files (default: $TMPDIR and /tmp)")
    args = parser.parse_args()
    workspace = args.workspace or os.path.join(os.path.dirname(__file__), "..", "..")

    log = []
    if args.log and os.path.exists(args.log):
        with open(args.log, errors="replace") as f:
            log = [re.sub(r"\x1b\[[0-9;]*[mK]", "", l.rstrip("\n")) for l in f]

    tmp_dirs = args.tmp_dir or sorted({tempfile.gettempdir(), "/tmp"})
    r = Reporter(workspace, args.build_dir, tmp_dirs)
    examples, tests = r.parse_summaries(log)
    messages = r.error_logs(log)
    found = r.scan_example_errors(examples)
    r.add_log_examples(examples, found, messages)
    r.scan_test_errors()
    test_pkgs = r.add_log_tests(tests, r.scan_package_tests(), messages)
    r.scan_log(log, {pkg for pkg, _ in examples} | {pkg for pkg, _ in found}, test_pkgs)
    r.drop_repeated_tests()

    r.annotate()
    summary = r.summary(log)
    if os.environ.get("GITHUB_STEP_SUMMARY"):
        with open(os.environ["GITHUB_STEP_SUMMARY"], "a") as f:
            f.write(summary)
    else:
        print(summary, file=sys.stderr)


if __name__ == "__main__":
    main()
