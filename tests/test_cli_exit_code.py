"""
Test the exit code of command line code generation: 0 on success, non-zero if no code was generated.

wxglade.py is run in a subprocess, as the other test modules may have created a wx.App in this process.

@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import io, os, re, shutil, subprocess, sys, tempfile, unittest

TESTS_PATH = os.path.dirname(os.path.abspath(__file__))
WXGLADE_PATH = os.path.dirname(TESTS_PATH)
WXGLADE = os.path.join(WXGLADE_PATH, "wxglade.py")

# runs wxglade.py with a code generator that raises an unexpected exception
BROKEN_WRITER = u"""
import runpy, sys
sys.path.insert(0, sys.argv[1])
try:
    import builtins
except ImportError:
    import __builtin__ as builtins
builtins._ = lambda s: s
import codegen
def finalize(self):
    raise RuntimeError("broken writer")
codegen.BaseLangCodeWriter.finalize = finalize
del sys.argv[:2]
runpy.run_path(sys.argv[0], run_name="__main__")
"""


class TestCLIExitCode(unittest.TestCase):
    "Build scripts rely on the exit code"

    def setUp(self):
        self.out_dir = tempfile.mkdtemp(prefix="wxglade_test_")
        self.addCleanup(shutil.rmtree, self.out_dir)
        with io.open(os.path.join(TESTS_PATH, "casefiles", "MenuTest.wxg"), encoding="utf-8") as f:
            self.project = f.read()

    def _replace(self, old, new):
        "modify the project"
        self.assertIn(old, self.project)
        self.project = self.project.replace(old, new)

    def _run(self, language, leafname, launcher=()):
        "run wxglade.py -g on the project; return exit code and output"
        project_path = os.path.join(self.out_dir, "project.wxg")
        with io.open(project_path, "w", encoding="utf-8") as f:
            f.write(self.project)
        cmd = [sys.executable] + list(launcher) + [WXGLADE, "-g", language]
        if leafname is not None:
            cmd += ["-o", os.path.join(self.out_dir, leafname)]
        cmd.append(project_path)
        process = subprocess.Popen(cmd, cwd=self.out_dir, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        output = process.communicate()[0].decode("utf-8", "replace")
        return process.returncode, output

    def _check_failure(self, language, leafname, message, launcher=()):
        returncode, output = self._run(language, leafname, launcher)
        self.assertIn(message, output)
        self.assertEqual(returncode, 1, output)
        # the real error must not be hidden by a failed attempt to show a dialog
        self.assertNotIn("PyNoAppError", output)

    def test_success(self):
        returncode, output = self._run("python", "out.py")
        self.assertEqual(returncode, 0, output)
        self.assertTrue(os.path.isfile(os.path.join(self.out_dir, "out.py")), output)

    def test_rejected_by_writer(self):
        self._check_failure("lisp", "out.lisp", "only supported for wx version 2.8")
        self.assertFalse(os.path.exists(os.path.join(self.out_dir, "out.lisp")))

    def test_no_output_path(self):
        self._replace('path="MenuTest.py"', 'path=""')
        self._check_failure("python", None, "You must specify an output file")

    def test_no_top_window(self):
        self._replace('top_window="MenuTest"', 'top_window=""')
        # a project without windows, as the first window would be selected automatically
        self.project = re.sub(r"(<application[^>]*>).*</application>", r"\1</application>", self.project, flags=re.S)
        self._check_failure("python", "out.py", "Please select a top window")

    def test_io_error(self):
        # the file name is too long for the file system
        self._check_failure("python", "x"*300 + ".py", "An IO related error has occurred")

    def test_encoding_error(self):
        self._replace('encoding="UTF-8" for_version', 'encoding="ISO-8859-1" for_version')
        self._replace("Manual", u"\u4e2d")
        self._check_failure("perl", "out.pl", "Could not convert generated source code to encoding")

    def test_internal_error(self):
        launcher = os.path.join(self.out_dir, "broken_writer.py")
        with io.open(launcher, "w", encoding="utf-8") as f:
            f.write(BROKEN_WRITER)
        self._check_failure("python", "out.py", "broken writer", [launcher, WXGLADE_PATH])


if __name__ == '__main__':
    unittest.main()
