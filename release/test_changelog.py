"""Unit tests for per-PR changelog fragment validation and release assembly."""
from contextlib import redirect_stdout
import io
import json
import os
from pathlib import Path
import shutil
import stat
import subprocess
import sys
import tempfile
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parent))
import changelog


def _rmtree_force(path):
    def _make_writable(func, target, _exc):
        os.chmod(target, stat.S_IWRITE | stat.S_IREAD)
        func(target)

    if sys.version_info >= (3, 12):
        shutil.rmtree(path, onexc=_make_writable)
    else:
        shutil.rmtree(path, onerror=_make_writable)


def run_git(repo, *args):
    env = os.environ.copy()
    env.update({
        'GIT_AUTHOR_NAME': 'Test User',
        'GIT_AUTHOR_EMAIL': 'test@example.invalid',
        'GIT_COMMITTER_NAME': 'Test User',
        'GIT_COMMITTER_EMAIL': 'test@example.invalid',
    })
    result = subprocess.run(
        ['git', '-c', 'core.autocrlf=false', '-c', 'core.eol=lf', *args],
        cwd=repo,
        env=env,
        capture_output=True,
        text=True,
        encoding='utf-8',
        check=True,
    )
    return result.stdout.strip()


class FragmentValidationTests(unittest.TestCase):
    def test_valid_filenames_and_categories(self):
        for category in changelog.CATEGORY_NAMES:
            slug, parsed = changelog.parse_fragment_filename(f'changelog.d/189-fix-thing.{category}.md')
            self.assertEqual('189-fix-thing', slug)
            self.assertEqual(category, parsed)

    def test_invalid_filenames_are_rejected(self):
        cases = [
            ('changelog.d/nested/189-fix.z3.md', 'no subdirectories'),
            ('changelog.d/189-fix.z3.txt', 'must end with'),
            ('changelog.d/189-fix.md', 'missing category'),
            ('changelog.d/189-fix.bogus.md', 'unknown category'),
            ('changelog.d/Bad_Slug.z3.md', 'invalid slug'),
            ('changelog.d/-leading-dash.z3.md', 'invalid slug'),
            ('changelog.d/README.md', 'is not a changelog fragment'),
        ]
        for path, pattern in cases:
            with self.subTest(path=path):
                with self.assertRaisesRegex(ValueError, pattern):
                    changelog.parse_fragment_filename(path)

    def test_invalid_contents_are_rejected(self):
        cases = [
            ('', 'empty'),
            ('   \n<!-- just a comment -->\n  ', 'empty'),
            ('TODO', 'placeholder'),
            ('* TBD.', 'placeholder'),
            ('# Heading\n\nBody text.', 'Markdown headings'),
            ('## Subsection\n\nBody text.', 'Markdown headings'),
        ]
        for body, pattern in cases:
            with self.subTest(body=body):
                with self.assertRaisesRegex(ValueError, pattern):
                    changelog.validate_fragment('changelog.d/100-fix.z3.md', body)

    def test_code_fence_hash_is_allowed_in_fragment(self):
        body = 'Fix cardinality parsing for:\n```clafer\n[ #this.A > 0 ]\n```\n'
        cleaned = changelog.validate_fragment_content('changelog.d/100-fix.frontend.md', body)
        self.assertIn('#this.A', cleaned)


class FormattingAndAssemblyTests(unittest.TestCase):
    def test_format_entry_normalizes_prose_and_auto_links_pr(self):
        self.assertEqual(
            '* Improve Z3 diagnostics ([#219](https://github.com/gsdlab/chocosolver/pull/219)).',
            changelog.format_entry('Improve Z3 diagnostics.', pr_number=219),
        )
        self.assertEqual(
            '* Improve Z3 diagnostics ([#219](https://github.com/gsdlab/chocosolver/pull/219), '
            'fixes [#190](https://github.com/gsdlab/chocosolver/issues/190)).',
            changelog.format_entry('- Improve Z3 diagnostics (fixes #190).', pr_number=219),
        )
        self.assertEqual(
            '* Preserve parent navigation ([#173](https://github.com/gsdlab/chocosolver/pull/173), '
            'gsdlab/clafer#148).',
            changelog.format_entry('* Preserve parent navigation (gsdlab/clafer#148).', pr_number=173),
        )
        # Merge PR link into existing parenthesized markdown-link refs and `addresses #N` refs.
        self.assertEqual(
            '* Fix Alloy scope check ([#264](https://github.com/gsdlab/chocosolver/pull/264), '
            '[#244](https://github.com/gsdlab/chocosolver/issues/244)).',
            changelog.format_entry(
                '* Fix Alloy scope check ([#244](https://github.com/gsdlab/chocosolver/issues/244)).',
                pr_number=264,
            ),
        )
        self.assertEqual(
            '* Fix Alloy scope check ([#264](https://github.com/gsdlab/chocosolver/pull/264), '
            'fixes [#244](https://github.com/gsdlab/chocosolver/issues/244)).',
            changelog.format_entry(
                '* Fix Alloy scope check (fixes [#244](https://github.com/gsdlab/chocosolver/issues/244)).',
                pr_number=264,
            ),
        )
        self.assertEqual(
            '* Preserve parent navigation ([#173](https://github.com/gsdlab/chocosolver/pull/173), '
            '[gsdlab/clafer#148](https://github.com/gsdlab/clafer/issues/148)).',
            changelog.format_entry(
                '* Preserve parent navigation ([gsdlab/clafer#148](https://github.com/gsdlab/clafer/issues/148)).',
                pr_number=173,
            ),
        )
        self.assertEqual(
            '* Add k-induction invariant synthesis (multi-slot) '
            '([#258](https://github.com/gsdlab/chocosolver/pull/258), '
            'fixes [#244](https://github.com/gsdlab/chocosolver/issues/244), '
            'addresses [#218](https://github.com/gsdlab/chocosolver/issues/218)).',
            changelog.format_entry(
                'Add k-induction invariant synthesis (multi-slot) '
                '(fixes [#244](https://github.com/gsdlab/chocosolver/issues/244), addresses #218).',
                pr_number=258,
            ),
        )
        # Do not duplicate when the PR link is already present.
        already = '* Improve Z3 diagnostics ([#219](https://github.com/gsdlab/chocosolver/pull/219)).'
        self.assertEqual(already, changelog.format_entry(already, pr_number=219))
        # Do not touch Clafer cardinality `#this.A`, parenthetical prose (even with inner parens),
        # or a bare trailing markdown link not wrapped in ref parentheses.
        clafer = '* Fix `#this.A` lowering (when optional).'
        self.assertEqual(
            '* Fix `#this.A` lowering (when optional) ([#250](https://github.com/gsdlab/chocosolver/pull/250)).',
            changelog.format_entry(clafer, pr_number=250),
        )
        self.assertEqual(
            '* Fix lowering (e.g., foo(bar)) ([#250](https://github.com/gsdlab/chocosolver/pull/250)).',
            changelog.format_entry('* Fix lowering (e.g., foo(bar)).', pr_number=250),
        )
        self.assertEqual(
            '* Fix [#244](https://github.com/gsdlab/chocosolver/issues/244) '
            '([#264](https://github.com/gsdlab/chocosolver/pull/264)).',
            changelog.format_entry(
                '* Fix [#244](https://github.com/gsdlab/chocosolver/issues/244).',
                pr_number=264,
            ),
        )

    def test_format_entry_preserves_sub_bullets(self):
        raw = 'Choco no longer:\n- crashes on empty sets\n- drops errors\n'
        formatted = changelog.format_entry(raw, pr_number=300)
        self.assertEqual(
            '* Choco no longer ([#300](https://github.com/gsdlab/chocosolver/pull/300)):\n'
            '  * crashes on empty sets\n'
            '  * drops errors',
            formatted,
        )

    def test_assemble_preserves_existing_flat_entries_in_same_version(self):
        existing = (
            '# chocosolver version 0.6.2, Unreleased\n\n'
            '* Existing flat entry about Alloy.\n\n'
            '# chocosolver version 0.6.1, Dec 22, 2026\n\n'
            '* Older release.\n'
        )
        grouped = {
            'z3': ['* New Z3 entry ([#280](https://github.com/gsdlab/chocosolver/pull/280)).'],
            'release': ['* New release entry.'],
        }
        result = changelog.assemble_changes_md(existing, '0.6.2', 'Dec 30, 2026', grouped)
        self.assertTrue(result.startswith('<!--\nDO NOT edit CHANGES.md directly'))
        self.assertIn('# chocosolver version 0.6.2, Dec 30, 2026\n\n* Existing flat entry about Alloy.', result)
        self.assertIn('## The Z3 backend\n\n* New Z3 entry', result)
        self.assertIn('## Release, packaging, and tests\n\n* New release entry.', result)
        self.assertIn('# chocosolver version 0.6.1, Dec 22, 2026', result)
        # Existing flat entry must remain before any newly added ## category section.
        self.assertLess(result.index('Existing flat entry'), result.index('## The Z3 backend'))

    def test_assemble_merges_into_existing_grouped_subsections_idempotently(self):
        existing = (
            changelog.CHANGES_HEADER_COMMENT
            + '# chocosolver version 0.6.3, Unreleased\n\n'
            + '## The Z3 backend\n\n'
            + '* Earlier Z3 fix.\n'
        )
        grouped = {
            'z3': ['* Newer Z3 fix.'],
            'alloy': ['* Alloy fix.'],
        }
        result = changelog.assemble_changes_md(existing, '0.6.3', 'Jan 10, 2027', grouped)
        self.assertEqual(1, result.count('## The Z3 backend'))
        self.assertIn('## The Z3 backend\n\n* Newer Z3 fix.\n* Earlier Z3 fix.', result)
        self.assertIn('## The Alloy backend\n\n* Alloy fix.', result)

    def test_assemble_prepends_new_version_section(self):
        existing = '# chocosolver version 0.6.2, Dec 30, 2026\n\n* Old.\n'
        grouped = {'frontend': ['* New parser feature.']}
        result = changelog.assemble_changes_md(existing, '0.6.3', 'Jan 15, 2027', grouped)
        self.assertIn('# chocosolver version 0.6.3, Jan 15, 2027\n\n## The language and frontend\n\n* New parser feature.', result)
        self.assertLess(result.index('0.6.3'), result.index('0.6.2'))


class GitWorkflowTests(unittest.TestCase):
    def setUp(self):
        self.repo = Path(tempfile.mkdtemp(prefix='changelog-test-'))
        self.addCleanup(_rmtree_force, self.repo)
        run_git(self.repo, 'init', '-b', 'release-0-6-2')
        (self.repo / 'pom.xml').write_text(
            '<project xmlns="http://maven.apache.org/POM/4.0.0"><version>0.6.2</version></project>\n',
            encoding='utf-8',
        )
        (self.repo / 'CHANGES.md').write_text(
            '# chocosolver version 0.6.2, Unreleased\n\n* Existing entry.\n',
            encoding='utf-8',
        )
        (self.repo / 'changelog.d').mkdir()
        (self.repo / 'changelog.d/README.md').write_text('# Fragments\n', encoding='utf-8')
        (self.repo / 'src.txt').write_text('v1\n', encoding='utf-8')
        run_git(self.repo, 'add', '.')
        run_git(self.repo, 'commit', '-m', 'Initial commit')
        self.base_sha = run_git(self.repo, 'rev-parse', 'HEAD')

    def test_regular_pr_with_valid_fragment_passes(self):
        run_git(self.repo, 'checkout', '-b', 'fix/something')
        (self.repo / 'src.txt').write_text('v2\n', encoding='utf-8')
        (self.repo / 'changelog.d/189-fix-something.z3.md').write_text(
            'Fix Z3 diagnostic for decimal literals (fixes #189).\n', encoding='utf-8'
        )
        # Works before commit (local working-tree mode).
        ok, errors, notes = changelog.check_pr(self.repo, base='release-0-6-2')
        self.assertTrue(ok, errors)
        self.assertEqual([], errors)
        self.assertTrue(any('189-fix-something.z3.md' in n for n in notes))

        # Works after commit as well.
        run_git(self.repo, 'add', '.')
        run_git(self.repo, 'commit', '-m', 'Fix something')
        head_sha = run_git(self.repo, 'rev-parse', 'HEAD')
        ok, errors, _ = changelog.check_pr(self.repo, base=self.base_sha, head=head_sha)
        self.assertTrue(ok, errors)

    def test_regular_pr_missing_fragment_fails_with_actionable_message(self):
        run_git(self.repo, 'checkout', '-b', 'fix/no-fragment')
        (self.repo / 'src.txt').write_text('v2\n', encoding='utf-8')
        run_git(self.repo, 'add', '.')
        run_git(self.repo, 'commit', '-m', 'Change without fragment')
        ok, errors, _ = changelog.check_pr(self.repo, base='release-0-6-2', head='HEAD')
        self.assertFalse(ok)
        self.assertTrue(any('Missing changelog fragment' in e and 'changelog.d/' in e for e in errors))

    def test_regular_pr_editing_changes_md_is_rejected(self):
        run_git(self.repo, 'checkout', '-b', 'fix/direct-edit')
        (self.repo / 'CHANGES.md').write_text(
            '# chocosolver version 0.6.2, Unreleased\n\n* Direct edit.\n* Existing entry.\n',
            encoding='utf-8',
        )
        (self.repo / 'changelog.d/189-direct.z3.md').write_text('Also added fragment.\n', encoding='utf-8')
        run_git(self.repo, 'add', '.')
        run_git(self.repo, 'commit', '-m', 'Direct CHANGES edit')
        ok, errors, _ = changelog.check_pr(self.repo, base='release-0-6-2', head='HEAD')
        self.assertFalse(ok)
        self.assertTrue(any('Do not edit CHANGES.md directly' in e for e in errors))
        self.assertTrue(
            any('git checkout $(git merge-base HEAD release-0-6-2) -- CHANGES.md' in e for e in errors),
            errors,
        )

    def test_regular_pr_with_no_changelog_label_passes(self):
        run_git(self.repo, 'checkout', '-b', 'chore/refactor')
        (self.repo / 'src.txt').write_text('refactored\n', encoding='utf-8')
        run_git(self.repo, 'add', '.')
        run_git(self.repo, 'commit', '-m', 'Internal refactor')
        ok, errors, notes = changelog.check_pr(
            self.repo, base='release-0-6-2', head='HEAD', labels=('no-changelog',)
        )
        self.assertTrue(ok, errors)
        self.assertTrue(any('no-changelog' in n for n in notes))

    def test_regular_pr_cannot_delete_existing_fragment(self):
        (self.repo / 'changelog.d/100-existing.choco.md').write_text('Existing.\n', encoding='utf-8')
        run_git(self.repo, 'add', '.')
        run_git(self.repo, 'commit', '-m', 'Add existing fragment (#250)')
        base = run_git(self.repo, 'rev-parse', 'HEAD')

        run_git(self.repo, 'checkout', '-b', 'fix/delete-fragment')
        (self.repo / 'changelog.d/100-existing.choco.md').unlink()
        (self.repo / 'changelog.d/101-mine.choco.md').write_text('My change.\n', encoding='utf-8')
        run_git(self.repo, 'add', '-A')
        run_git(self.repo, 'commit', '-m', 'Accidentally delete another fragment')
        ok, errors, _ = changelog.check_pr(self.repo, base=base, head='HEAD')
        self.assertFalse(ok)
        self.assertTrue(any('must not delete existing changelog fragments' in e for e in errors))

    def test_github_event_synthetic_merge_and_release_pr(self):
        # Commit an unreleased fragment on release-0-6-2 (simulating a squash-merged PR #281).
        (self.repo / 'changelog.d/204-z3-quantifier.z3.md').write_text(
            'Z3 lowers guarded integer quantifiers (fixes #204).\n', encoding='utf-8'
        )
        run_git(self.repo, 'add', '.')
        run_git(self.repo, 'commit', '-m', 'Lower guarded integer quantifiers (#281)')
        release_base = run_git(self.repo, 'rev-parse', 'HEAD')

        # Build the changelog for release 0.6.2 and verify auto-PR-linking + fragment deletion.
        run_git(self.repo, 'checkout', '-b', 'chore/cut-0-6-2')
        rc = changelog.main([
            '--root', str(self.repo), 'build', '--date', 'Dec 30, 2026',
        ])
        self.assertEqual(0, rc)
        self.assertFalse((self.repo / 'changelog.d/204-z3-quantifier.z3.md').exists())
        changes = (self.repo / 'CHANGES.md').read_text(encoding='utf-8')
        self.assertIn('# chocosolver version 0.6.2, Dec 30, 2026', changes)
        self.assertIn(
            '* Z3 lowers guarded integer quantifiers '
            '([#281](https://github.com/gsdlab/chocosolver/pull/281), '
            'fixes [#204](https://github.com/gsdlab/chocosolver/issues/204)).',
            changes,
        )
        run_git(self.repo, 'add', '-A')
        run_git(self.repo, 'commit', '-m', 'Assemble 0.6.2 changelog')
        head_sha = run_git(self.repo, 'rev-parse', 'HEAD')

        # Simulate GitHub pull_request synthetic merge commit (HEAD^1 == base_sha).
        run_git(self.repo, 'checkout', '--detach', release_base)
        run_git(self.repo, 'merge', '--no-ff', '-m', 'Merge PR', head_sha)
        event = {
            'pull_request': {
                'base': {'ref': 'release-0-6-2', 'sha': release_base},
                'head': {'ref': 'chore/cut-0-6-2', 'sha': head_sha},
                'labels': [{'name': 'release'}],
            }
        }
        event_file = self.repo / 'event.json'
        event_file.write_text(json.dumps(event), encoding='utf-8')
        summary_file = self.repo / 'summary.md'
        rc = changelog.main([
            '--root', str(self.repo), 'check',
            '--github-event', str(event_file),
            '--summary-file', str(summary_file),
        ])
        self.assertEqual(0, rc)
        self.assertIn('Passed.', summary_file.read_text(encoding='utf-8'))

    def test_release_branch_into_master_rejects_leftover_fragments(self):
        # Create master at initial commit, and leave a fragment on release-0-6-2.
        run_git(self.repo, 'branch', 'master', self.base_sha)
        (self.repo / 'changelog.d/205-leftover.alloy.md').write_text('Leftover entry.\n', encoding='utf-8')
        run_git(self.repo, 'add', '.')
        run_git(self.repo, 'commit', '-m', 'Add leftover (#282)')
        head_sha = run_git(self.repo, 'rev-parse', 'HEAD')

        event = {
            'pull_request': {
                'base': {'ref': 'master', 'sha': self.base_sha},
                'head': {'ref': 'release-0-6-2', 'sha': head_sha},
                'labels': [],
            }
        }
        ok, errors, _ = changelog.check_pr(self.repo, github_event=event)
        self.assertFalse(ok)
        self.assertTrue(any('unreleased fragments remain' in e for e in errors))

    def test_stacked_pr_and_merge_commit_pr_detection_and_dry_run(self):
        # First PR merged via a regular merge commit onto release-0-6-2.
        run_git(self.repo, 'checkout', '-b', 'stack/pr-265')
        (self.repo / 'changelog.d/265-bag.z3.md').write_text('First stacked change.\n', encoding='utf-8')
        run_git(self.repo, 'add', '.')
        run_git(self.repo, 'commit', '-m', 'Implement first stacked change')
        stack_sha = run_git(self.repo, 'rev-parse', 'HEAD')

        # Second stacked PR targets stack/pr-265 and adds its own fragment.
        run_git(self.repo, 'checkout', '-b', 'fix/stacked-second')
        (self.repo / 'changelog.d/277-second.z3.md').write_text('Second stacked change.\n', encoding='utf-8')
        run_git(self.repo, 'add', '.')
        run_git(self.repo, 'commit', '-m', 'Implement second stacked change')
        second_sha = run_git(self.repo, 'rev-parse', 'HEAD')

        ok, errors, notes = changelog.check_pr(self.repo, base=stack_sha, head=second_sha)
        self.assertTrue(ok, errors)
        self.assertTrue(any('277-second.z3.md' in n for n in notes))

        # Merge first stacked PR with a GitHub-style merge commit and test PR detection.
        run_git(self.repo, 'checkout', 'release-0-6-2')
        run_git(self.repo, 'merge', '--no-ff', '-m', 'Merge pull request #265 from kbak/stack/pr-265', stack_sha)
        self.assertEqual(265, changelog.detect_pr_number(self.repo, 'changelog.d/265-bag.z3.md'))

        # Verify --dry-run does not modify CHANGES.md or delete the fragment.
        before = (self.repo / 'CHANGES.md').read_text(encoding='utf-8')
        buf = io.StringIO()
        with redirect_stdout(buf):
            rc = changelog.main(['--root', str(self.repo), 'build', '--dry-run', '--flat'])
        self.assertEqual(0, rc)
        self.assertIn('* First stacked change ([#265](https://github.com/gsdlab/chocosolver/pull/265)).', buf.getvalue())
        self.assertEqual(before, (self.repo / 'CHANGES.md').read_text(encoding='utf-8'))
        self.assertTrue((self.repo / 'changelog.d/265-bag.z3.md').exists())

    def test_synthetic_merge_when_base_moved_ahead_and_source_date_epoch(self):
        # Feature branch adds a fragment from base_sha.
        run_git(self.repo, 'checkout', '-b', 'feat/race')
        (self.repo / 'changelog.d/290-race.cli.md').write_text('CLI improvement.\n', encoding='utf-8')
        run_git(self.repo, 'add', '.')
        run_git(self.repo, 'commit', '-m', 'CLI improvement')
        head_sha = run_git(self.repo, 'rev-parse', 'HEAD')

        # Base branch advances by another commit after the webhook payload captured base_sha.
        run_git(self.repo, 'checkout', 'release-0-6-2')
        (self.repo / 'other.txt').write_text('advanced\n', encoding='utf-8')
        run_git(self.repo, 'add', '.')
        run_git(self.repo, 'commit', '-m', 'Unrelated commit on base')
        newer_base = run_git(self.repo, 'rev-parse', 'HEAD')

        # Synthetic GitHub merge commit merges head_sha onto newer_base while event has older base_sha.
        run_git(self.repo, 'checkout', '--detach', newer_base)
        run_git(self.repo, 'merge', '--no-ff', '-m', 'Merge PR', head_sha)
        event = {
            'pull_request': {
                'base': {'ref': 'release-0-6-2', 'sha': self.base_sha},
                'head': {'ref': 'feat/race', 'sha': head_sha},
                'labels': [],
            }
        }
        ok, errors, _ = changelog.check_pr(self.repo, github_event=event)
        self.assertTrue(ok, errors)

        old_epoch = os.environ.get('SOURCE_DATE_EPOCH')
        os.environ['SOURCE_DATE_EPOCH'] = '1798675200'  # 2026-12-31 UTC
        try:
            self.assertEqual('Dec 31, 2026', changelog.resolve_date('today'))
        finally:
            if old_epoch is None:
                os.environ.pop('SOURCE_DATE_EPOCH', None)
            else:
                os.environ['SOURCE_DATE_EPOCH'] = old_epoch


if __name__ == '__main__':
    unittest.main()
