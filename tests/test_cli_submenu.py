"""
Test command line code generation for a project with submenus.

wxglade.py is run in a subprocess, as the other test modules may have created a wx.App in this process.

@license: MIT (see LICENSE.txt) - THIS PROGRAM COMES WITH NO WARRANTY
"""

import os, shutil, subprocess, sys, tempfile, unittest

TESTS_PATH = os.path.dirname(os.path.abspath(__file__))
WXGLADE_PATH = os.path.dirname(TESTS_PATH)


class TestCLISubmenu(unittest.TestCase):
    "Loading a submenu must not require a wx.App"

    def setUp(self):
        self.out_dir = tempfile.mkdtemp(prefix="wxglade_test_")
        self.addCleanup(shutil.rmtree, self.out_dir)

    def _generate(self, language, leafname):
        "run wxglade.py -g on MenuTest.wxg and return the generated source code"
        out_path = os.path.join(self.out_dir, leafname)
        cmd = [sys.executable, os.path.join(WXGLADE_PATH, "wxglade.py"), "-g", language, "-o", out_path,
               os.path.join(TESTS_PATH, "casefiles", "MenuTest.wxg")]
        process = subprocess.Popen(cmd, cwd=self.out_dir, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        output = process.communicate()[0].decode("utf-8", "replace")
        self.assertEqual(process.returncode, 0, output)
        self.assertTrue(os.path.isfile(out_path), output)
        with open(out_path, "rb") as f:
            return f.read().decode("utf-8")

    def test_python(self):
        source = self._generate("python", "MenuTest.py")
        # each of the four menus has one submenu "Radio"
        self.assertEqual(source.count('"Radio", wxglade_tmp_menu_sub'), 4, source)

    def test_xrc(self):
        source = self._generate("XRC", "MenuTest.xrc")
        self.assertEqual(source.count("<label>Radio</label>"), 4, source)


if __name__ == '__main__':
    unittest.main()
