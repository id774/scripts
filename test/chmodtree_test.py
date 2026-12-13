#!/usr/bin/env python

########################################################################
# chmodtree_test.py: Tests for chmodtree.py
#
#  Description:
#  This test suite is designed to test the chmodtree.py script, focusing on
#  recursive normalization of file permissions, directory permissions, owner,
#  and group within a specified directory tree.
#
#  The tests cover command construction, default mismatch-only filtering,
#  forced all-entry reapplication, batched find -exec ... {} + execution,
#  owner/group normalization with chown, the default exclusion of symbolic
#  links from ownership normalization and the --chown-symlinks opt-in,
#  command availability checks, and exit status propagation.
#
#  Author: id774 (More info: https://id774.net)
#  Source Code: https://github.com/id774/scripts
#  License: The GPL version 3, or LGPL version 3 (Dual License).
#  Contact: idnanashi@gmail.com
#
#  Running the tests:
#  Execute the test script from the command line:
#      python test/chmodtree_test.py
#
#  Test Cases:
#    - Verify that -h displays the usage and ownership options and exits with code 0.
#    - Verify that short and long ownership options accept the same values.
#    - Verify that combined permission and ownership options produce equivalent parser results.
#    - Verify check_filesystem_tool does nothing (no output, no exit) when the
#      command exists and is executable.
#    - Verify check_filesystem_tool prints an error and exits with code 127 when
#      the command does not exist.
#    - Verify check_filesystem_tool prints an error and exits with code 126 when
#      the command exists but is not executable.
#    - Verify find_filesystem_tool_candidate skips a non-executable PATH
#      candidate and returns a later executable one.
#    - Verify find_filesystem_tool_candidate returns the non-executable
#      candidate when no PATH entry is executable.
#    - Verify find_filesystem_tool_candidate returns None when no PATH entry contains the command.
#    - Verify octal permission mode detection for numeric and symbolic modes.
#    - Verify base find command construction with and without name patterns.
#    - Apply chmod to files only with numeric mode and mismatch-only filtering.
#    - Apply chmod to directories only with sudo and Linux chmod -c behavior.
#    - Apply chmod to both files and directories with a name pattern.
#    - Apply chmod with symbolic mode without mismatch-only permission filtering.
#    - Apply chmod with --force without mismatch-only permission filtering.
#    - Build chown specs for user, group, and user:group normalization.
#    - Build owner/group mismatch filters for chown.
#    - Build the symbolic link inclusion/exclusion filter for chown.
#    - Apply chown to user and group only when entries differ, excluding symbolic links by default.
#    - Apply chown to all matched entries with --force, still excluding symbolic links by default.
#    - Apply chown with --chown-symlinks to include symbolic links using chown -h.
#    - Apply chown with --force and --chown-symlinks combined.
#    - Apply chmod and chown together and verify execution order.
#    - Verify chmodtree returns the first non-zero exit status while continuing remaining operations.
#    - Verify main checks chmod only when chmod options are used.
#    - Verify main checks chown only when owner/group options are used.
#
#  Version History:
#  v1.7 2026-12-13
#       Add regression tests for the short ownership options and help output.
#  v1.6 2026-09-17
#       Add regression coverage for find_filesystem_tool_candidate() continuing
#       past non-executable PATH candidates to a later executable one.
#  v1.5 2026-07-10
#       Expand tests for chmodtree.py v3.2 default exclusion of symbolic links from owner/group
#       normalization, the --chown-symlinks opt-in, and the always-on chown -h dereference-safe invocation.
#  v1.4 2026-06-14
#       Expanded tests for chmodtree.py v3.1 owner/group normalization, default mismatch-only behavior, --force, symbolic chmod
#       modes, octal mode detection, chown command construction, conditional command checks, and combined chmod/chown execution.
#  v1.3 2026-06-13
#       Updated expected chmodtree command construction for argument-list execution, batched
#       find -exec ... {} + usage, chmod -- mode separation, and command failure propagation.
#  v1.2 2025-04-14
#       Unify error and info message formatting with stderr and prefix tags.
#  v1.1 2024-01-28
#       Added individual test cases for check_command function to verify
#       behavior with existing, nonexistent, and non-executable commands.
#  v1.0 2023-12-15
#       Initial release.
#
########################################################################

import os
import subprocess
import sys
import unittest
from unittest.mock import MagicMock, call, patch

# Adjust the path to import script from the parent directory
sys.path.append(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
import chmodtree


class TestChmodTree(unittest.TestCase):
    """ Unit tests for the chmodtree.py script. """

    def make_options(self, sudo=False, quiet=True, files=None, dirs=None,
                     name=None, user=None, group=None, chown_symlinks=False,
                     force=False):
        """ Create a simple options object for chmodtree tests. """
        options = MagicMock()
        options.sudo = sudo
        options.quiet = quiet
        options.files = files
        options.dirs = dirs
        options.name = name
        options.user = user
        options.group = group
        options.chown_symlinks = chown_symlinks
        options.force = force
        return options

    def test_usage_shows_help(self):
        """ Test that -h prints the script header and exits successfully. """
        script_dir = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
        script_path = os.path.join(script_dir, 'chmodtree.py')

        proc = subprocess.Popen(['python', script_path, '-h'],
                                stdout=subprocess.PIPE,
                                stderr=subprocess.PIPE)
        out, err = proc.communicate()

        self.assertEqual(proc.returncode, 0)
        self.assertIn('Usage:', out.decode('utf-8'))
        self.assertIn('-u USER, --user=USER', out.decode('utf-8'))
        self.assertIn('-g GROUP, --group=GROUP', out.decode('utf-8'))
        self.assertIn('--chown-symlinks', out.decode('utf-8'))
        self.assertIn('--force', out.decode('utf-8'))

    def test_ownership_option_aliases(self):
        """ Test short and long ownership options with the actual parser. """
        cases = [
            ([], None, None),
            (['-u', 'root'], 'root', None),
            (['-g', 'adm'], None, 'adm'),
            (['--user', 'root'], 'root', None),
            (['--group', 'adm'], None, 'adm'),
            (['-u', 'root', '-g', 'adm'], 'root', 'adm'),
            (['-uroot', '-gadm'], 'root', 'adm'),
            (['--user=root', '--group=adm'], 'root', 'adm'),
            (['--user', 'root', '--group', 'adm'], 'root', 'adm'),
            (['-u', 'root', '--group', 'adm'], 'root', 'adm'),
            (['--user', 'root', '-g', 'adm'], 'root', 'adm'),
            (['--u', 'root', '--g', 'adm'], 'root', 'adm'),
            (['--user', 'first', '-u', 'root', '-g', 'first', '--group', 'adm'],
             'root', 'adm'),
        ]
        for arguments, user, group in cases:
            options, args = chmodtree.setup_option_parser().parse_args(arguments + ['target'])
            self.assertEqual(options.user, user)
            self.assertEqual(options.group, group)
            self.assertEqual(args, ['target'])

    def test_combined_ownership_short_options_match_long_options(self):
        """ Test equivalent option values for combined permission and ownership requests. """
        parser = chmodtree.setup_option_parser()
        short_options, short_args = parser.parse_args([
            '-s', '-q', '-u', 'root', '-g', 'root', '-d', '0755', '-f', '0644', 'target tree'
        ])
        long_options, long_args = parser.parse_args([
            '-s', '-q', '--user', 'root', '--group', 'root', '-d', '0755', '-f', '0644', 'target tree'
        ])
        self.assertEqual(vars(short_options), vars(long_options))
        self.assertEqual(short_args, ['target tree'])
        self.assertEqual(long_args, ['target tree'])
        self.assertEqual(short_options.user, 'root')
        self.assertEqual(short_options.group, 'root')
        self.assertEqual(short_options.dirs, '0755')
        self.assertEqual(short_options.files, '0644')
        self.assertTrue(short_options.sudo)
        self.assertTrue(short_options.quiet)

    @patch('chmodtree.os.access')
    @patch('chmodtree.find_filesystem_tool_candidate')
    @patch('chmodtree.sys.exit')
    @patch('chmodtree.print')
    def test_check_filesystem_tool_with_existing_executable_command(self, mock_print, mock_exit, mock_find_filesystem_tool_candidate, mock_access):
        """ Test check_filesystem_tool with a command that exists and is executable. """
        mock_find_filesystem_tool_candidate.return_value = '/usr/bin/command'
        mock_access.return_value = True
        chmodtree.check_filesystem_tool('command')
        mock_exit.assert_not_called()
        mock_print.assert_not_called()

    @patch('chmodtree.os.access')
    @patch('chmodtree.find_filesystem_tool_candidate')
    @patch('chmodtree.sys.exit')
    @patch('chmodtree.print')
    def test_check_filesystem_tool_with_nonexistent_command(self, mock_print, mock_exit, mock_find_filesystem_tool_candidate, mock_access):
        """ Test check_filesystem_tool with a command that does not exist. """
        mock_find_filesystem_tool_candidate.return_value = None
        chmodtree.check_filesystem_tool('nonexistent')
        mock_print.assert_called_with("[ERROR] Command 'nonexistent' is not installed. Please install nonexistent and try again.", file=sys.stderr)
        mock_exit.assert_called_with(127)

    @patch('chmodtree.os.access')
    @patch('chmodtree.find_filesystem_tool_candidate')
    @patch('chmodtree.sys.exit')
    @patch('chmodtree.print')
    def test_check_filesystem_tool_with_nonexecutable_command(self, mock_print, mock_exit, mock_find_filesystem_tool_candidate, mock_access):
        """ Test check_filesystem_tool with a command that exists but is not executable. """
        mock_find_filesystem_tool_candidate.return_value = '/usr/bin/nonexecutable'
        mock_access.return_value = False
        chmodtree.check_filesystem_tool('nonexecutable')
        mock_print.assert_called_with("[ERROR] Command 'nonexecutable' is not executable. Please check the permissions.", file=sys.stderr)
        mock_exit.assert_called_with(126)

    @patch('chmodtree.os.access')
    @patch('chmodtree.os.path.isfile')
    @patch.dict('chmodtree.os.environ', {'PATH': '/first/bin:/second/bin'})
    def test_find_filesystem_tool_candidate_skips_non_executable_to_later_executable(self, mock_isfile, mock_access):
        """ Test find_filesystem_tool_candidate returns a later executable candidate when an earlier one is not executable. """
        mock_isfile.return_value = True
        mock_access.side_effect = lambda path, mode: path == '/second/bin/cmd'
        result = chmodtree.find_filesystem_tool_candidate('cmd')
        self.assertEqual(result, '/second/bin/cmd')

    @patch('chmodtree.os.access')
    @patch('chmodtree.os.path.isfile')
    @patch.dict('chmodtree.os.environ', {'PATH': '/first/bin:/second/bin'})
    def test_find_filesystem_tool_candidate_returns_non_executable_when_no_executable_found(self, mock_isfile, mock_access):
        """ Test find_filesystem_tool_candidate returns the non-executable candidate when no PATH entry is executable. """
        mock_isfile.return_value = True
        mock_access.return_value = False
        result = chmodtree.find_filesystem_tool_candidate('cmd')
        self.assertEqual(result, '/first/bin/cmd')

    @patch('chmodtree.os.access')
    @patch('chmodtree.os.path.isfile')
    @patch.dict('chmodtree.os.environ', {'PATH': '/first/bin:/second/bin'})
    def test_find_filesystem_tool_candidate_returns_none_when_no_candidate_found(self, mock_isfile, mock_access):
        """ Test find_filesystem_tool_candidate returns None when no PATH entry contains the command. """
        mock_isfile.return_value = False
        result = chmodtree.find_filesystem_tool_candidate('cmd')
        self.assertIsNone(result)
        mock_access.assert_not_called()

    def test_is_octal_mode_accepts_numeric_modes(self):
        """ Test octal mode detection for supported numeric permission forms. """
        self.assertTrue(chmodtree.is_octal_mode('644'))
        self.assertTrue(chmodtree.is_octal_mode('0644'))
        self.assertTrue(chmodtree.is_octal_mode('1777'))
        self.assertTrue(chmodtree.is_octal_mode('02755'))

    def test_is_octal_mode_rejects_symbolic_and_invalid_modes(self):
        """ Test octal mode detection rejects symbolic and invalid modes. """
        self.assertFalse(chmodtree.is_octal_mode(None))
        self.assertFalse(chmodtree.is_octal_mode(''))
        self.assertFalse(chmodtree.is_octal_mode('u+rw'))
        self.assertFalse(chmodtree.is_octal_mode('a+rX'))
        self.assertFalse(chmodtree.is_octal_mode('0888'))
        self.assertFalse(chmodtree.is_octal_mode('64'))

    def test_build_find_command_without_name(self):
        """ Test base find command construction without a name pattern. """
        options = self.make_options()
        self.assertEqual(chmodtree.build_find_command(options, 'test dir'),
                         ['find', 'test dir'])

    def test_build_find_command_with_name(self):
        """ Test base find command construction with a name pattern. """
        options = self.make_options(name='*.py')
        self.assertEqual(chmodtree.build_find_command(options, 'test dir'),
                         ['find', 'test dir', '-name', '*.py'])

    @patch('chmodtree.os_exec')
    def test_files_chmod_uses_mismatch_filter_by_default(self, mock_os_exec):
        """ Test chmod application to files only uses ! -perm for numeric mode. """
        mock_os_exec.return_value = 0
        options = self.make_options(
            sudo=False,
            quiet=True,
            files='0644',
            dirs=None,
            name='*.py'
        )

        status = chmodtree.chmodtree(options, 'testdir1')

        self.assertEqual(status, 0)
        mock_os_exec.assert_called_once_with([
            'find', 'testdir1',
            '-name', '*.py',
            '-type', 'f',
            '!', '-perm', '0644',
            '-exec', 'chmod',
            '--', '0644', '{}', '+'
        ])

    @patch('chmodtree.sys.platform', 'linux')
    @patch('chmodtree.os_exec')
    def test_dirs_chmod_with_sudo_uses_linux_changes_option(self, mock_os_exec):
        """ Test chmod application to directories only, using sudo and chmod -c. """
        mock_os_exec.return_value = 0
        options = self.make_options(
            sudo=True,
            quiet=False,
            files=None,
            dirs='0755',
            name=None
        )

        status = chmodtree.chmodtree(options, 'testdir2')

        self.assertEqual(status, 0)
        mock_os_exec.assert_called_once_with([
            'sudo',
            'find', 'testdir2',
            '-type', 'd',
            '!', '-perm', '0755',
            '-exec', 'chmod',
            '-c',
            '--', '0755', '{}', '+'
        ])

    @patch('chmodtree.os_exec')
    def test_files_and_dirs_chmod_with_pattern(self, mock_os_exec):
        """ Test chmod application to both files and directories with a name pattern. """
        mock_os_exec.return_value = 0
        options = self.make_options(
            sudo=True,
            quiet=True,
            files='0600',
            dirs='0700',
            name='*.rb'
        )

        status = chmodtree.chmodtree(options, 'testdir3')

        self.assertEqual(status, 0)
        expected_calls = [
            call([
                'sudo',
                'find', 'testdir3',
                '-name', '*.rb',
                '-type', 'f',
                '!', '-perm', '0600',
                '-exec', 'chmod',
                '--', '0600', '{}', '+'
            ]),
            call([
                'sudo',
                'find', 'testdir3',
                '-name', '*.rb',
                '-type', 'd',
                '!', '-perm', '0700',
                '-exec', 'chmod',
                '--', '0700', '{}', '+'
            ])
        ]
        self.assertEqual(mock_os_exec.call_args_list, expected_calls)

    @patch('chmodtree.sys.platform', 'linux')
    @patch('chmodtree.os_exec')
    def test_files_and_dirs_sudo_verbose_chmod(self, mock_os_exec):
        """ Test chmod application to files and directories with sudo and verbose output. """
        mock_os_exec.return_value = 0
        options = self.make_options(
            sudo=True,
            quiet=False,
            files='0640',
            dirs='0750',
            name='*.txt'
        )

        status = chmodtree.chmodtree(options, 'testdir4')

        self.assertEqual(status, 0)
        expected_calls = [
            call([
                'sudo',
                'find', 'testdir4',
                '-name', '*.txt',
                '-type', 'f',
                '!', '-perm', '0640',
                '-exec', 'chmod',
                '-c',
                '--', '0640', '{}', '+'
            ]),
            call([
                'sudo',
                'find', 'testdir4',
                '-name', '*.txt',
                '-type', 'd',
                '!', '-perm', '0750',
                '-exec', 'chmod',
                '-c',
                '--', '0750', '{}', '+'
            ])
        ]
        self.assertEqual(mock_os_exec.call_args_list, expected_calls)

    @patch('chmodtree.os_exec')
    def test_symbolic_chmod_does_not_use_permission_filter(self, mock_os_exec):
        """ Test symbolic chmod modes are not pre-filtered with ! -perm. """
        mock_os_exec.return_value = 0
        options = self.make_options(
            sudo=False,
            quiet=True,
            files='u+rw',
            dirs=None,
            name='*.conf'
        )

        status = chmodtree.chmodtree(options, 'testdir5')

        self.assertEqual(status, 0)
        mock_os_exec.assert_called_once_with([
            'find', 'testdir5',
            '-name', '*.conf',
            '-type', 'f',
            '-exec', 'chmod',
            '--', 'u+rw', '{}', '+'
        ])

    @patch('chmodtree.os_exec')
    def test_force_chmod_does_not_use_permission_filter(self, mock_os_exec):
        """ Test --force disables mismatch-only permission filtering. """
        mock_os_exec.return_value = 0
        options = self.make_options(
            sudo=False,
            quiet=True,
            files='0644',
            dirs='0755',
            force=True
        )

        status = chmodtree.chmodtree(options, 'testdir6')

        self.assertEqual(status, 0)
        expected_calls = [
            call([
                'find', 'testdir6',
                '-type', 'f',
                '-exec', 'chmod',
                '--', '0644', '{}', '+'
            ]),
            call([
                'find', 'testdir6',
                '-type', 'd',
                '-exec', 'chmod',
                '--', '0755', '{}', '+'
            ])
        ]
        self.assertEqual(mock_os_exec.call_args_list, expected_calls)

    def test_build_chown_spec_with_user_and_group(self):
        """ Test chown spec construction for user:group. """
        options = self.make_options(user='root', group='adm')
        self.assertEqual(chmodtree.build_chown_spec(options), 'root:adm')

    def test_build_chown_spec_with_user_only(self):
        """ Test chown spec construction for user only. """
        options = self.make_options(user='root')
        self.assertEqual(chmodtree.build_chown_spec(options), 'root')

    def test_build_chown_spec_with_group_only(self):
        """ Test chown spec construction for group only. """
        options = self.make_options(group='adm')
        self.assertEqual(chmodtree.build_chown_spec(options), ':adm')

    def test_build_chown_spec_without_user_or_group(self):
        """ Test chown spec construction without owner/group returns None. """
        options = self.make_options()
        self.assertIsNone(chmodtree.build_chown_spec(options))

    def test_build_chown_filter_with_user_and_group(self):
        """ Test owner/group mismatch filter construction. """
        options = self.make_options(user='root', group='adm')
        self.assertEqual(
            chmodtree.build_chown_filter(options),
            ['(', '!', '-user', 'root', '-o', '!', '-group', 'adm', ')']
        )

    def test_build_chown_filter_with_user_only(self):
        """ Test owner mismatch filter construction. """
        options = self.make_options(user='root')
        self.assertEqual(
            chmodtree.build_chown_filter(options),
            ['!', '-user', 'root']
        )

    def test_build_chown_filter_with_group_only(self):
        """ Test group mismatch filter construction. """
        options = self.make_options(group='adm')
        self.assertEqual(
            chmodtree.build_chown_filter(options),
            ['!', '-group', 'adm']
        )

    def test_build_chown_filter_with_force(self):
        """ Test --force disables owner/group mismatch filtering. """
        options = self.make_options(user='root', group='adm', force=True)
        self.assertEqual(chmodtree.build_chown_filter(options), [])

    def test_build_chown_type_filter_excludes_symlinks_by_default(self):
        """ Test symbolic links are excluded from ownership normalization by default. """
        options = self.make_options(user='root', group='root')
        self.assertEqual(
            chmodtree.build_chown_type_filter(options),
            ['!', '-type', 'l']
        )

    def test_build_chown_type_filter_includes_symlinks_when_opted_in(self):
        """ Test --chown-symlinks includes symbolic links in ownership normalization. """
        options = self.make_options(user='root', group='root', chown_symlinks=True)
        self.assertEqual(chmodtree.build_chown_type_filter(options), [])

    @patch('chmodtree.sys.platform', 'linux')
    @patch('chmodtree.os_exec')
    def test_chown_user_and_group_command(self, mock_os_exec):
        """ Test normalization uses chown -h, excludes symlinks, and applies mismatch filters. """
        mock_os_exec.return_value = 0
        options = self.make_options(
            sudo=False,
            quiet=False,
            user='root',
            group='root'
        )

        status = chmodtree.chmodtree(options, 'testdir7')

        self.assertEqual(status, 0)
        mock_os_exec.assert_called_once_with([
            'find', 'testdir7',
            '!', '-type', 'l',
            '(', '!', '-user', 'root', '-o', '!', '-group', 'root', ')',
            '-exec', 'chown', '-h',
            '-c',
            '--', 'root:root', '{}', '+'
        ])

    @patch('chmodtree.os_exec')
    def test_chown_group_only_command(self, mock_os_exec):
        """ Test group-only normalization uses chown :group, chown -h, and excludes symlinks. """
        mock_os_exec.return_value = 0
        options = self.make_options(
            sudo=True,
            quiet=True,
            group='adm'
        )

        status = chmodtree.chmodtree(options, 'testdir8')

        self.assertEqual(status, 0)
        mock_os_exec.assert_called_once_with([
            'sudo',
            'find', 'testdir8',
            '!', '-type', 'l',
            '!', '-group', 'adm',
            '-exec', 'chown', '-h',
            '--', ':adm', '{}', '+'
        ])

    @patch('chmodtree.os_exec')
    def test_force_chown_command(self, mock_os_exec):
        """ Test --force applies chown to all entries but still excludes symlinks by default. """
        mock_os_exec.return_value = 0
        options = self.make_options(
            sudo=False,
            quiet=True,
            user='root',
            group='root',
            force=True
        )

        status = chmodtree.chmodtree(options, 'testdir9')

        self.assertEqual(status, 0)
        mock_os_exec.assert_called_once_with([
            'find', 'testdir9',
            '!', '-type', 'l',
            '-exec', 'chown', '-h',
            '--', 'root:root', '{}', '+'
        ])

    @patch('chmodtree.os_exec')
    def test_chown_symlinks_option_includes_symlinks_with_dereference_safe_chown(self, mock_os_exec):
        """ Test --chown-symlinks includes symlinks and uses chown -h on the link itself. """
        mock_os_exec.return_value = 0
        options = self.make_options(
            sudo=False,
            quiet=True,
            user='root',
            group='root',
            chown_symlinks=True
        )

        status = chmodtree.chmodtree(options, 'testdir9b')

        self.assertEqual(status, 0)
        mock_os_exec.assert_called_once_with([
            'find', 'testdir9b',
            '(', '!', '-user', 'root', '-o', '!', '-group', 'root', ')',
            '-exec', 'chown', '-h',
            '--', 'root:root', '{}', '+'
        ])

    @patch('chmodtree.os_exec')
    def test_force_and_chown_symlinks_combined(self, mock_os_exec):
        """ Test --force and --chown-symlinks apply chown -h to all entries including symlinks. """
        mock_os_exec.return_value = 0
        options = self.make_options(
            sudo=False,
            quiet=True,
            user='root',
            group='root',
            chown_symlinks=True,
            force=True
        )

        status = chmodtree.chmodtree(options, 'testdir9c')

        self.assertEqual(status, 0)
        mock_os_exec.assert_called_once_with([
            'find', 'testdir9c',
            '-exec', 'chown', '-h',
            '--', 'root:root', '{}', '+'
        ])

    @patch('chmodtree.os_exec')
    def test_combined_chmod_and_chown_execution_order(self, mock_os_exec):
        """ Test chmod files, chmod dirs, and chown run in a stable order. """
        mock_os_exec.return_value = 0
        options = self.make_options(
            sudo=True,
            quiet=True,
            files='0644',
            dirs='0755',
            user='root',
            group='root',
            name='*.sh'
        )

        status = chmodtree.chmodtree(options, 'testdir10')

        self.assertEqual(status, 0)
        expected_calls = [
            call([
                'sudo',
                'find', 'testdir10',
                '-name', '*.sh',
                '-type', 'f',
                '!', '-perm', '0644',
                '-exec', 'chmod',
                '--', '0644', '{}', '+'
            ]),
            call([
                'sudo',
                'find', 'testdir10',
                '-name', '*.sh',
                '-type', 'd',
                '!', '-perm', '0755',
                '-exec', 'chmod',
                '--', '0755', '{}', '+'
            ]),
            call([
                'sudo',
                'find', 'testdir10',
                '-name', '*.sh',
                '!', '-type', 'l',
                '(', '!', '-user', 'root', '-o', '!', '-group', 'root', ')',
                '-exec', 'chown', '-h',
                '--', 'root:root', '{}', '+'
            ])
        ]
        self.assertEqual(mock_os_exec.call_args_list, expected_calls)

    @patch('chmodtree.os_exec')
    def test_chmodtree_returns_first_nonzero_status(self, mock_os_exec):
        """ Test chmodtree returns the first non-zero status while continuing later operations. """
        mock_os_exec.side_effect = [5, 7, 9]
        options = self.make_options(
            sudo=False,
            quiet=True,
            files='0644',
            dirs='0755',
            user='root',
            group='root'
        )

        status = chmodtree.chmodtree(options, 'testdir11')

        self.assertEqual(status, 5)
        self.assertEqual(mock_os_exec.call_count, 3)

    @patch('chmodtree.os_exec')
    def test_chmodtree_returns_later_nonzero_status_when_first_succeeds(self, mock_os_exec):
        """ Test chmodtree returns a later non-zero status when earlier operations succeed. """
        mock_os_exec.side_effect = [0, 7, 9]
        options = self.make_options(
            sudo=False,
            quiet=True,
            files='0644',
            dirs='0755',
            user='root',
            group='root'
        )

        status = chmodtree.chmodtree(options, 'testdir12')

        self.assertEqual(status, 7)
        self.assertEqual(mock_os_exec.call_count, 3)

    @patch('chmodtree.check_sudo')
    @patch('chmodtree.chmodtree')
    @patch('chmodtree.check_filesystem_tool')
    @patch('chmodtree.setup_option_parser')
    def test_main_checks_chmod_only_when_chmod_options_are_used(self, mock_parser_setup, mock_check_filesystem_tool, mock_chmodtree, mock_check_sudo):
        """ Test main checks chmod when file or directory modes are requested. """
        parser = MagicMock()
        options = self.make_options(files='0644', dirs=None, user=None, group=None, sudo=False)
        parser.parse_args.return_value = (options, ['target'])
        mock_parser_setup.return_value = parser
        mock_chmodtree.return_value = 0

        status = chmodtree.main()

        self.assertEqual(status, 0)
        mock_check_filesystem_tool.assert_has_calls([call('find'), call('chmod')])
        self.assertNotIn(call('chown'), mock_check_filesystem_tool.call_args_list)
        mock_check_sudo.assert_not_called()
        mock_chmodtree.assert_called_once_with(options, 'target')

    @patch('chmodtree.check_sudo')
    @patch('chmodtree.chmodtree')
    @patch('chmodtree.check_filesystem_tool')
    @patch('chmodtree.setup_option_parser')
    def test_main_checks_chown_only_when_owner_or_group_options_are_used(self, mock_parser_setup, mock_check_filesystem_tool, mock_chmodtree, mock_check_sudo):
        """ Test main checks chown when owner or group normalization is requested. """
        parser = MagicMock()
        options = self.make_options(files=None, dirs=None, user='root', group='root', sudo=True)
        parser.parse_args.return_value = (options, ['target'])
        mock_parser_setup.return_value = parser
        mock_chmodtree.return_value = 0

        status = chmodtree.main()

        self.assertEqual(status, 0)
        mock_check_filesystem_tool.assert_has_calls([call('find'), call('chown')])
        self.assertNotIn(call('chmod'), mock_check_filesystem_tool.call_args_list)
        mock_check_sudo.assert_called_once()
        mock_chmodtree.assert_called_once_with(options, 'target')

    @patch('chmodtree.chmodtree')
    @patch('chmodtree.check_filesystem_tool')
    @patch('chmodtree.setup_option_parser')
    def test_main_returns_one_when_argument_count_is_invalid(self, mock_parser_setup, mock_check_filesystem_tool, mock_chmodtree):
        """ Test main returns 1 and prints help when the directory argument is missing. """
        parser = MagicMock()
        options = self.make_options()
        parser.parse_args.return_value = (options, [])
        mock_parser_setup.return_value = parser

        status = chmodtree.main()

        self.assertEqual(status, 1)
        parser.print_help.assert_called_once()
        mock_check_filesystem_tool.assert_not_called()
        mock_chmodtree.assert_not_called()


if __name__ == '__main__':
    unittest.main()
