#!/usr/bin/env python

########################################################################
# erase_history_test.py: Unit Tests for erase_history.py
#
#  Description:
#  This test suite validates the behavior of erase_history.py, which removes
#  the last N history lines from ~/.zsh_history with optional confirmation and
#  quiet mode. Tests focus on argument parsing, safety limits, confirmation
#  handling, output formatting, and atomic file updates.
#
#  Author: id774 (More info: https://id774.net)
#  Source Code: https://github.com/id774/scripts
#  License: The GPL version 3, or LGPL version 3 (Dual License).
#  Contact: idnanashi@gmail.com
#
#  Usage:
#      python test/erase_history_test.py
#
#  Requirements:
#  - Python Version: 3.1 or later
#
#  Test Cases:
#    - Parse default args as (n=1, quiet=False)
#    - Parse shorthand "-2" as (n=2, quiet=False)
#    - Parse "-n 2" as (n=2, quiet=False)
#    - Parse "-q" as (n=1, quiet=True)
#    - Parse "-q -2" as (n=2, quiet=True)
#    - Reject invalid N (<=0) and too-large N (> MAX_REMOVE_LINES)
#    - In quiet mode, delete without prompting and produce no output
#    - In non-quiet mode, show "Will remove" lines and delete only on y/yes
#    - Abort on non-y/yes and keep the history file unchanged
#    - Keep erase_history invocation in history when it is the last entry
#    - Detect self invocation in EXTENDED_HISTORY format and keep it
#    - Detect self invocation via full path and keep it
#    - Detect self invocation via symlink path and keep it
#    - Detect self invocation via PATH lookup and keep it
#    - Detect self invocation via alias names in environment and keep it
#    - Delete the last line normally when the last entry is not self invocation
#    - Report a missing history file as status 1.
#    - Return success without prompting or rewriting when no removable lines exist.
#    - Abort the atomic replacement and keep the original history file when
#      permission preservation on the temporary file fails.
#
#  Version History:
#  v1.4 2026-09-20
#       Cover permission-preservation failure before atomic history replacement.
#  v1.3 2026-09-08
#       Cover missing-file failure and no-removable-line no-op behavior.
#  v1.2 2026-02-25
#       Update self invocation tests for path-based detection and add symlink coverage.
#       Support alias-based self invocation via ERASE_HISTORY_SELF_NAMES.
#  v1.1 2026-02-15
#       Add tests to ensure erase_history invocation is preserved when it is
#       the last history entry and preceding lines are removed instead.
#  v1.0 2026-01-10
#       Initial release.
#
########################################################################

import os
import sys
import tempfile
import unittest

try:
    import builtins
except ImportError:  # pragma: no cover (Python 2 fallback, not used)
    import __builtin__ as builtins  # type: ignore

try:
    import io
except ImportError:  # pragma: no cover
    import StringIO as io  # type: ignore


# Allow running tests from repository root or from test/ directory.
REPO_ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
if REPO_ROOT not in sys.path:
    sys.path.insert(0, REPO_ROOT)

import erase_history  # noqa: E402


class _StdCapture(object):
    """
    Capture stdout/stderr for a context.
    """

    def __init__(self):
        self._old_out = None
        self._old_err = None
        self.out = None
        self.err = None

    def __enter__(self):
        self._old_out = sys.stdout
        self._old_err = sys.stderr
        self.out = io.StringIO()
        self.err = io.StringIO()
        sys.stdout = self.out
        sys.stderr = self.err
        return self

    def __exit__(self, exc_type, exc, tb):
        sys.stdout = self._old_out
        sys.stderr = self._old_err
        return False


class _InputPatch(object):
    """
    Patch builtins.input to return a fixed string.
    """

    def __init__(self, value):
        self._value = value
        self._old_input = None

    def __enter__(self):
        self._old_input = getattr(builtins, "input")
        setattr(builtins, "input", lambda prompt="": self._value)
        return self

    def __exit__(self, exc_type, exc, tb):
        setattr(builtins, "input", self._old_input)
        return False


def _write_file(path, lines):
    """
    Write lines to a file with UTF-8 encoding.
    """
    f = open(path, "w", encoding="utf-8", errors="replace")
    try:
        for line in lines:
            f.write(line)
    finally:
        f.close()


def _read_file(path):
    """
    Read entire file contents with UTF-8 encoding.
    """
    f = open(path, "r", encoding="utf-8", errors="replace")
    try:
        return f.read()
    finally:
        f.close()


class EraseHistoryTest(unittest.TestCase):

    def test_parse_args_default(self):
        n, quiet = erase_history.parse_args([])
        self.assertEqual(1, n)
        self.assertEqual(False, quiet)

    def test_parse_args_shorthand(self):
        n, quiet = erase_history.parse_args(["-2"])
        self.assertEqual(2, n)
        self.assertEqual(False, quiet)

    def test_parse_args_n_option(self):
        n, quiet = erase_history.parse_args(["-n", "2"])
        self.assertEqual(2, n)
        self.assertEqual(False, quiet)

    def test_parse_args_quiet(self):
        n, quiet = erase_history.parse_args(["-q"])
        self.assertEqual(1, n)
        self.assertEqual(True, quiet)

    def test_parse_args_quiet_shorthand(self):
        n, quiet = erase_history.parse_args(["-q", "-2"])
        self.assertEqual(2, n)
        self.assertEqual(True, quiet)

    def test_validate_n_rejects_non_positive(self):
        with _StdCapture() as cap:
            try:
                erase_history.validate_n(0)
                self.fail("Expected SystemExit")
            except SystemExit as e:
                self.assertEqual(2, e.code)
        self.assertIn("N must be >= 1", cap.err.getvalue())

    def test_validate_n_rejects_too_large(self):
        with _StdCapture() as cap:
            try:
                erase_history.validate_n(erase_history.MAX_REMOVE_LINES + 1)
                self.fail("Expected SystemExit")
            except SystemExit as e:
                self.assertEqual(2, e.code)
        self.assertIn("N must be <=", cap.err.getvalue())

    def test_erase_quiet_deletes_without_output(self):
        tmpdir = tempfile.mkdtemp()
        try:
            history_path = os.path.join(tmpdir, ".zsh_history")
            _write_file(history_path, ["one\n", "two\n", "three\n"])

            with _StdCapture() as cap:
                erase_history.erase_tail_lines(history_path, 1, True)

            self.assertEqual("", cap.out.getvalue())
            self.assertEqual("", cap.err.getvalue())
            self.assertEqual("one\ntwo\n", _read_file(history_path))
        finally:
            try:
                for fn in os.listdir(tmpdir):
                    os.unlink(os.path.join(tmpdir, fn))
            except Exception:
                pass
            try:
                os.rmdir(tmpdir)
            except Exception:
                pass

    def test_erase_nonquiet_prompts_and_deletes_on_yes(self):
        tmpdir = tempfile.mkdtemp()
        try:
            history_path = os.path.join(tmpdir, ".zsh_history")
            _write_file(history_path, ["one\n", "two\n", "three\n"])

            with _InputPatch("y"), _StdCapture() as cap:
                erase_history.erase_tail_lines(history_path, 2, False)

            out = cap.out.getvalue()
            self.assertIn("[INFO] Will remove line: two", out)
            self.assertIn("[INFO] Will remove line: three", out)
            self.assertIn("[INFO] Deleted", out)
            self.assertEqual("one\n", _read_file(history_path))
        finally:
            try:
                for fn in os.listdir(tmpdir):
                    os.unlink(os.path.join(tmpdir, fn))
            except Exception:
                pass
            try:
                os.rmdir(tmpdir)
            except Exception:
                pass

    def test_erase_nonquiet_aborts_on_non_yes_and_keeps_file(self):
        tmpdir = tempfile.mkdtemp()
        try:
            history_path = os.path.join(tmpdir, ".zsh_history")
            original_lines = ["one\n", "two\n", "three\n"]
            _write_file(history_path, original_lines)

            with _InputPatch("no"), _StdCapture() as cap:
                try:
                    erase_history.erase_tail_lines(history_path, 1, False)
                    self.fail("Expected SystemExit")
                except SystemExit as e:
                    self.assertEqual(1, e.code)

            out = cap.out.getvalue()
            self.assertIn("[INFO] Will remove line: three", out)
            self.assertIn("[INFO] Aborted", out)
            self.assertEqual("".join(original_lines), _read_file(history_path))
        finally:
            try:
                for fn in os.listdir(tmpdir):
                    os.unlink(os.path.join(tmpdir, fn))
            except Exception:
                pass
            try:
                os.rmdir(tmpdir)
            except Exception:
                pass

    def test_keep_self_invocation_and_delete_preceding(self):
        tmpdir = tempfile.mkdtemp()
        try:
            self_path = os.path.realpath(getattr(erase_history, "__file__", ""))
            if not self_path:
                self.fail("erase_history.__file__ is not available")

            history_path = os.path.join(tmpdir, ".zsh_history")
            _write_file(history_path, [
                "cmd1\n",
                "cmd2\n",
                self_path + "\n",
            ])

            erase_history.erase_tail_lines(history_path, 1, True)

            # Remove the preceding line and keep the self invocation
            self.assertEqual("cmd1\n%s\n" % self_path, _read_file(history_path))
        finally:
            try:
                for fn in os.listdir(tmpdir):
                    os.unlink(os.path.join(tmpdir, fn))
            except Exception:
                pass
            try:
                os.rmdir(tmpdir)
            except Exception:
                pass

    def test_keep_self_invocation_extended_history_format(self):
        tmpdir = tempfile.mkdtemp()
        try:
            self_path = os.path.realpath(getattr(erase_history, "__file__", ""))
            if not self_path:
                self.fail("erase_history.__file__ is not available")

            history_path = os.path.join(tmpdir, ".zsh_history")
            _write_file(history_path, [
                ": 1700000000:0;cmd1\n",
                ": 1700000001:0;cmd2\n",
                ": 1700000002:0;%s\n" % self_path,
            ])

            erase_history.erase_tail_lines(history_path, 1, True)

            self.assertEqual(
                ": 1700000000:0;cmd1\n: 1700000002:0;%s\n" % self_path,
                _read_file(history_path),
            )
        finally:
            try:
                for fn in os.listdir(tmpdir):
                    os.unlink(os.path.join(tmpdir, fn))
            except Exception:
                pass
            try:
                os.rmdir(tmpdir)
            except Exception:
                pass

    def test_keep_self_invocation_full_path_format(self):
        tmpdir = tempfile.mkdtemp()
        try:
            self_path = os.path.realpath(getattr(erase_history, "__file__", ""))
            if not self_path:
                self.fail("erase_history.__file__ is not available")

            history_path = os.path.join(tmpdir, ".zsh_history")
            _write_file(history_path, [
                "cmd1\n",
                "cmd2\n",
                self_path + " -2\n",
            ])

            erase_history.erase_tail_lines(history_path, 1, True)

            # Remove the preceding line and keep the self invocation (full path)
            self.assertEqual("cmd1\n%s -2\n" % self_path, _read_file(history_path))
        finally:
            try:
                for fn in os.listdir(tmpdir):
                    os.unlink(os.path.join(tmpdir, fn))
            except Exception:
                pass
            try:
                os.rmdir(tmpdir)
            except Exception:
                pass

    def test_keep_self_invocation_symlink_path(self):
        tmpdir = tempfile.mkdtemp()
        try:
            self_path = os.path.realpath(getattr(erase_history, "__file__", ""))
            if not self_path:
                self.fail("erase_history.__file__ is not available")

            link_path = os.path.join(tmpdir, "eh.py")
            try:
                os.symlink(self_path, link_path)
            except (AttributeError, NotImplementedError, OSError):
                # Symlink may be unavailable on some platforms/filesystems
                return

            history_path = os.path.join(tmpdir, ".zsh_history")
            _write_file(history_path, [
                "cmd1\n",
                "cmd2\n",
                link_path + "\n",
            ])

            erase_history.erase_tail_lines(history_path, 1, True)

            # Remove the preceding line and keep the invocation via symlink
            self.assertEqual("cmd1\n%s\n" % link_path, _read_file(history_path))
        finally:
            try:
                for fn in os.listdir(tmpdir):
                    os.unlink(os.path.join(tmpdir, fn))
            except Exception:
                pass
            try:
                os.rmdir(tmpdir)
            except Exception:
                pass

    def test_keep_self_invocation_via_path_lookup(self):
        tmpdir = tempfile.mkdtemp()
        old_path = os.environ.get("PATH", "")
        try:
            self_path = os.path.realpath(getattr(erase_history, "__file__", ""))
            if not self_path:
                self.fail("erase_history.__file__ is not available")

            # Create a PATH-resolvable name that points to this script.
            cmd_name = "erase_history.py"
            cmd_path = os.path.join(tmpdir, cmd_name)
            try:
                os.symlink(self_path, cmd_path)
            except (AttributeError, NotImplementedError, OSError):
                # If the symbolic link cannot be created, skip the rest of this test.
                return

            # Prepend temp dir to PATH so "erase_history.py" resolves to cmd_path.
            os.environ["PATH"] = tmpdir + os.pathsep + old_path

            history_path = os.path.join(tmpdir, ".zsh_history")
            _write_file(history_path, [
                "cmd1\n",
                "cmd2\n",
                cmd_name + "\n",
            ])

            erase_history.erase_tail_lines(history_path, 1, True)

            # Remove the preceding line and keep the command name invocation
            self.assertEqual("cmd1\n%s\n" % cmd_name, _read_file(history_path))
        finally:
            os.environ["PATH"] = old_path
            try:
                for fn in os.listdir(tmpdir):
                    os.unlink(os.path.join(tmpdir, fn))
            except Exception:
                pass
            try:
                os.rmdir(tmpdir)
            except Exception:
                pass

    def test_keep_self_invocation_via_alias_names_env(self):
        tmpdir = tempfile.mkdtemp()
        old_env = os.environ.get("ERASE_HISTORY_SELF_NAMES")
        try:
            os.environ["ERASE_HISTORY_SELF_NAMES"] = "eh,hh"

            history_path = os.path.join(tmpdir, ".zsh_history")
            _write_file(history_path, [
                "cmd1\n",
                "cmd2\n",
                "hh\n",
            ])

            erase_history.erase_tail_lines(history_path, 1, True)

            # Remove the preceding line and keep the alias invocation
            self.assertEqual("cmd1\nhh\n", _read_file(history_path))
        finally:
            if old_env is None:
                try:
                    del os.environ["ERASE_HISTORY_SELF_NAMES"]
                except Exception:
                    pass
            else:
                os.environ["ERASE_HISTORY_SELF_NAMES"] = old_env
            try:
                for fn in os.listdir(tmpdir):
                    os.unlink(os.path.join(tmpdir, fn))
            except Exception:
                pass
            try:
                os.rmdir(tmpdir)
            except Exception:
                pass

    def test_delete_last_when_not_self_invocation(self):
        tmpdir = tempfile.mkdtemp()
        try:
            history_path = os.path.join(tmpdir, ".zsh_history")
            _write_file(history_path, [
                "cmd1\n",
                "cmd2\n",
                "othercmd\n",
            ])

            erase_history.erase_tail_lines(history_path, 1, True)

            # Remove the last line normally
            self.assertEqual("cmd1\ncmd2\n", _read_file(history_path))
        finally:
            try:
                for fn in os.listdir(tmpdir):
                    os.unlink(os.path.join(tmpdir, fn))
            except Exception:
                pass
            try:
                os.rmdir(tmpdir)
            except Exception:
                pass

    def test_missing_history_file_reports_status_1(self):
        tmpdir = tempfile.mkdtemp()
        try:
            history_path = os.path.join(tmpdir, ".zsh_history")

            with _StdCapture() as cap:
                try:
                    erase_history.erase_tail_lines(history_path, 1, False)
                    self.fail("Expected SystemExit")
                except SystemExit as e:
                    self.assertEqual(1, e.code)

            self.assertIn("History file does not exist", cap.err.getvalue())
        finally:
            try:
                os.rmdir(tmpdir)
            except Exception:
                pass

    def test_erase_nonquiet_no_removable_lines_skips_prompt_and_rewrite(self):
        tmpdir = tempfile.mkdtemp()
        try:
            history_path = os.path.join(tmpdir, ".zsh_history")
            _write_file(history_path, [])

            def _fail_input(prompt=""):
                self.fail("input() must not be called when there are no removable lines")

            def _fail_mkstemp(*args, **kwargs):
                self.fail("tempfile.mkstemp() must not be called when there are no removable lines")

            old_input = getattr(builtins, "input")
            old_mkstemp = tempfile.mkstemp
            setattr(builtins, "input", _fail_input)
            tempfile.mkstemp = _fail_mkstemp
            try:
                with _StdCapture() as cap:
                    erase_history.erase_tail_lines(history_path, 1, False)
            finally:
                setattr(builtins, "input", old_input)
                tempfile.mkstemp = old_mkstemp

            self.assertIn("[INFO] No history lines to remove.", cap.out.getvalue())
            self.assertEqual("", cap.err.getvalue())
            self.assertEqual("", _read_file(history_path))
        finally:
            try:
                for fn in os.listdir(tmpdir):
                    os.unlink(os.path.join(tmpdir, fn))
            except Exception:
                pass
            try:
                os.rmdir(tmpdir)
            except Exception:
                pass

    def test_erase_quiet_no_removable_lines_is_silent(self):
        tmpdir = tempfile.mkdtemp()
        try:
            history_path = os.path.join(tmpdir, ".zsh_history")
            _write_file(history_path, [])

            def _fail_input(prompt=""):
                self.fail("input() must not be called when there are no removable lines")

            def _fail_mkstemp(*args, **kwargs):
                self.fail("tempfile.mkstemp() must not be called when there are no removable lines")

            old_input = getattr(builtins, "input")
            old_mkstemp = tempfile.mkstemp
            setattr(builtins, "input", _fail_input)
            tempfile.mkstemp = _fail_mkstemp
            try:
                with _StdCapture() as cap:
                    erase_history.erase_tail_lines(history_path, 1, True)
            finally:
                setattr(builtins, "input", old_input)
                tempfile.mkstemp = old_mkstemp

            self.assertEqual("", cap.out.getvalue())
            self.assertEqual("", cap.err.getvalue())
            self.assertEqual("", _read_file(history_path))
        finally:
            try:
                for fn in os.listdir(tmpdir):
                    os.unlink(os.path.join(tmpdir, fn))
            except Exception:
                pass
            try:
                os.rmdir(tmpdir)
            except Exception:
                pass

    def test_chmod_failure_aborts_atomic_replace(self):
        tmpdir = tempfile.mkdtemp()
        try:
            history_path = os.path.join(tmpdir, ".zsh_history")
            original_lines = ["one\n", "two\n", "three\n"]
            _write_file(history_path, original_lines)

            old_chmod = os.chmod

            def _fail_chmod(path, mode):
                raise OSError("simulated chmod failure")

            os.chmod = _fail_chmod
            try:
                with _StdCapture() as cap:
                    try:
                        erase_history.erase_tail_lines(history_path, 1, True)
                        self.fail("Expected SystemExit")
                    except SystemExit as e:
                        self.assertEqual(1, e.code)
            finally:
                os.chmod = old_chmod

            self.assertIn("[ERROR] Failed to update history file", cap.err.getvalue())
            self.assertEqual("".join(original_lines), _read_file(history_path))
            self.assertEqual([os.path.basename(history_path)], os.listdir(tmpdir))
        finally:
            try:
                for fn in os.listdir(tmpdir):
                    os.unlink(os.path.join(tmpdir, fn))
            except Exception:
                pass
            try:
                os.rmdir(tmpdir)
            except Exception:
                pass


def main():
    """
    Run unit tests.
    """
    suite = unittest.TestLoader().loadTestsFromTestCase(EraseHistoryTest)
    result = unittest.TextTestRunner(verbosity=0).run(suite)
    return 0 if result.wasSuccessful() else 1


if __name__ == "__main__":
    sys.exit(main())
