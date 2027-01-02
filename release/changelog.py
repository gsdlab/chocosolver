"""Validate per-PR changelog fragments and assemble them into CHANGES.md.

Regular pull requests must add a fragment under ``changelog.d/<slug>.<category>.md``
instead of editing ``CHANGES.md`` directly, avoiding merge conflicts across parallel PRs.
Before a release, ``python3 release/changelog.py build`` merges all fragments into
``CHANGES.md`` (auto-linking squash-merge PR numbers from git history) and deletes them.
"""
import argparse
from datetime import datetime, timezone
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import xml.etree.ElementTree as ET

ROOT = Path(__file__).resolve().parents[1]
FRAGMENTS_DIR = 'changelog.d'
CHANGES_FILE = 'CHANGES.md'
DEFAULT_REPO_URL = 'https://github.com/gsdlab/clafer-java'

CATEGORIES = (
    ('z3', 'The Z3 backend'),
    ('alloy', 'The Alloy backend'),
    ('choco', 'The Choco-solver backend'),
    ('frontend', 'The language and frontend'),
    ('lsp', 'The language server'),
    ('cli', 'clafersg and CLI'),
    ('release', 'Release, packaging, and tests'),
    ('other', 'Other changes'),
)
CATEGORY_TITLES = dict(CATEGORIES)
CATEGORY_NAMES = tuple(name for name, _ in CATEGORIES)
IGNORED_FILES = frozenset({'README.md', '.gitkeep'})
SKIP_LABELS = frozenset({'no-changelog', 'skip-changelog'})
RELEASE_LABELS = frozenset({'release'})

SLUG_PATTERN = re.compile(r'^[a-z0-9][a-z0-9-]*$')
PLACEHOLDER_PATTERN = re.compile(
    r'^(?:[-*+]\s+)?(?:todo|tbd|fixme|none|n/a|placeholder|\.{2,})[.!?\s]*$',
    re.IGNORECASE,
)
HTML_COMMENT_PATTERN = re.compile(r'<!--.*?-->', re.DOTALL)
VERSION_HEADING_PATTERN = re.compile(r'^#\s+chocosolver\s+version\s+([^\s,]+)\s*,\s*(.+?)\s*$')
TRAILING_PAREN_PATTERN = re.compile(
    r'^(?P<prefix>.*?)\s*\((?P<inner>(?:[^()]|\([^()]*\))+)\)(?P<punct>[.!?]?)$'
)
ISSUE_REF_TOKEN_PATTERN = re.compile(
    r'^(?:(?:fixes|closes|resolves|addresses)\s+)?(?:\[#\d+\]\([^)]+\)|\[[^\]]+#\d+\]\([^)]+\)|(?:[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+)?#\d+)$',
    re.IGNORECASE,
)

CHANGES_HEADER_COMMENT = (
    '<!--\n'
    'DO NOT edit CHANGES.md directly in regular pull requests; add a fragment under\n'
    'changelog.d/ instead (see changelog.d/README.md) to avoid merge conflicts.\n'
    'Before a release, run: python3 release/changelog.py build --date "<Month Day, Year>"\n'
    '-->\n\n'
)


def git(root, *args, check=True):
    result = subprocess.run(
        ['git', '-c', 'core.quotepath=false', *args],
        cwd=root,
        capture_output=True,
        text=True,
        encoding='utf-8',
        errors='replace',
    )
    if check and result.returncode != 0:
        detail = result.stderr.strip() or result.stdout.strip() or f'exit code {result.returncode}'
        raise RuntimeError(f"git {' '.join(args)} failed: {detail}")
    return result


def natural_key(text):
    return [int(part) if part.isdigit() else part for part in re.split(r'(\d+)', text)]


def is_ignored_fragment_path(rel_posix):
    parts = Path(rel_posix).parts
    return len(parts) == 2 and parts[0] == FRAGMENTS_DIR and parts[1] in IGNORED_FILES


def parse_fragment_filename(rel_posix):
    """Validate a path under changelog.d/ and return (slug, category)."""
    parts = Path(rel_posix).parts
    if len(parts) != 2 or parts[0] != FRAGMENTS_DIR:
        raise ValueError(
            f'{rel_posix}: fragments must live directly inside {FRAGMENTS_DIR}/ '
            f'as <slug>.<category>.md (no subdirectories).'
        )
    filename = parts[1]
    if filename in IGNORED_FILES:
        raise ValueError(f'{rel_posix}: {filename} is not a changelog fragment.')
    if not filename.endswith('.md'):
        raise ValueError(
            f'{rel_posix}: fragment filenames must end with .<category>.md '
            f"(valid categories: {', '.join(CATEGORY_NAMES)})."
        )
    stem = filename[:-3]
    slug, dot, category = stem.rpartition('.')
    if not dot or not slug:
        raise ValueError(
            f'{rel_posix}: missing category in filename; expected <slug>.<category>.md '
            f"(valid categories: {', '.join(CATEGORY_NAMES)}), e.g. "
            f'{FRAGMENTS_DIR}/189-decimal-diagnostic.frontend.md.'
        )
    if category not in CATEGORY_TITLES:
        raise ValueError(
            f'{rel_posix}: unknown category {category!r}; expected one of: '
            f"{', '.join(CATEGORY_NAMES)}."
        )
    if not SLUG_PATTERN.fullmatch(slug):
        raise ValueError(
            f'{rel_posix}: invalid slug {slug!r}; use lowercase ASCII letters, digits, '
            f'and hyphens only (matching ^[a-z0-9][a-z0-9-]*$), e.g. '
            f'{FRAGMENTS_DIR}/189-decimal-diagnostic.{category}.md.'
        )
    return slug, category


def validate_fragment_content(rel_posix, text):
    """Validate the Markdown content of a changelog fragment and return cleaned text."""
    stripped = HTML_COMMENT_PATTERN.sub('', text).strip()
    if not stripped:
        raise ValueError(f'{rel_posix}: changelog fragment is empty.')
    if PLACEHOLDER_PATTERN.fullmatch(stripped):
        raise ValueError(
            f'{rel_posix}: changelog fragment looks like a placeholder ({stripped!r}); '
            'write a concise user-facing summary of the change.'
        )
    in_fence = False
    for line in stripped.splitlines():
        trimmed = line.lstrip()
        if trimmed.startswith('```') or trimmed.startswith('~~~'):
            in_fence = not in_fence
            continue
        if not in_fence and re.match(r'^#{1,6}\s', trimmed):
            raise ValueError(
                f'{rel_posix}: do not include Markdown headings ({trimmed!r}) in a fragment; '
                'version and section headings are generated automatically at release time.'
            )
    return stripped


def validate_fragment(rel_posix, text):
    slug, category = parse_fragment_filename(rel_posix)
    cleaned = validate_fragment_content(rel_posix, text)
    return slug, category, cleaned


def detect_pr_number(root, rel_posix):
    """Return the GitHub PR number from the commit that added rel_posix, if detectable."""
    for extra in (('--first-parent',), ()):
        result = git(
            root, 'log', '-1', *extra, '--diff-filter=A', '--format=%s', '--', rel_posix,
            check=False,
        )
        if result.returncode != 0:
            continue
        subject = result.stdout.strip()
        if not subject:
            continue
        squash = re.search(r'\(#(\d+)\)\s*$', subject)
        if squash:
            return int(squash.group(1))
        merge = re.match(r'^Merge pull request #(\d+)\b', subject)
        if merge:
            return int(merge.group(1))
    return None


def _is_ref_list(inner):
    tokens = [token.strip() for token in inner.split(',')]
    return bool(tokens) and all(ISSUE_REF_TOKEN_PATTERN.fullmatch(token) for token in tokens)


def _expand_issue_refs(inner, repo_url):
    def replace(match):
        number = match.group(1)
        return f'[#{number}]({repo_url}/issues/{number})'
    # Only convert bare #NNN tokens (not already markdown links or cross-repo org/repo#NNN).
    return re.sub(r'(?<![\[/\w])#(\d+)\b', replace, inner)


def _pr_already_linked(text, pr_number):
    pattern = re.compile(
        rf'(?:/pull/{pr_number}\b|\[#{pr_number}\]\([^)]+/pull/{pr_number}\)|(?<![`/\w])#{pr_number}\b)'
    )
    return bool(pattern.search(text))


def _attach_pr_link(line, pr_number, repo_url):
    pr_link = f'[#{pr_number}]({repo_url}/pull/{pr_number})'
    stripped = line.rstrip()
    match = TRAILING_PAREN_PATTERN.match(stripped)
    if match and _is_ref_list(match.group('inner')):
        expanded = _expand_issue_refs(match.group('inner').strip(), repo_url)
        return f"{match.group('prefix')} ({pr_link}, {expanded}){match.group('punct')}"
    if stripped.endswith(('.', '!', '?')):
        return f'{stripped[:-1]} ({pr_link}){stripped[-1]}'
    if stripped.endswith(':'):
        return f'{stripped[:-1]} ({pr_link}):'
    return f'{stripped} ({pr_link})'


def format_entry(text, pr_number=None, repo_url=DEFAULT_REPO_URL):
    """Normalize a fragment into one or more Markdown `* ` bullets and attach PR link."""
    lines = text.strip().splitlines()
    while lines and not lines[0].strip():
        lines.pop(0)
    while lines and not lines[-1].strip():
        lines.pop()

    # Normalize top-level bullet form.
    first = lines[0]
    if re.match(r'^[-*]\s+', first):
        normalized = []
        for line in lines:
            if re.match(r'^-\s+', line):
                normalized.append('* ' + line[2:])
            elif re.match(r'^(\s+)-\s+', line):
                indent = re.match(r'^(\s+)-\s+', line).group(1)
                normalized.append(indent + '* ' + line[len(indent) + 2:])
            else:
                normalized.append(line)
    else:
        normalized = ['* ' + first]
        for line in lines[1:]:
            if not line.strip():
                normalized.append('')
            elif re.match(r'^\s+[-*]\s+', line):
                indent = re.match(r'^(\s+)[-*]\s+', line).group(1)
                normalized.append(indent + '* ' + line[len(indent) + 2:])
            elif re.match(r'^[-*]\s+', line):
                normalized.append('  * ' + line[2:])
            elif line.startswith('  '):
                normalized.append(line)
            else:
                normalized.append('  ' + line)

    full_text = '\n'.join(normalized)
    if pr_number is not None and not _pr_already_linked(full_text, pr_number):
        # Attach to the end of the first bullet paragraph (before any blank line or sub-bullet).
        target = 0
        for index in range(1, len(normalized)):
            line = normalized[index]
            if not line.strip() or re.match(r'^\s*[-*]\s+', line):
                break
            target = index
        normalized[target] = _attach_pr_link(normalized[target], pr_number, repo_url)
    return '\n'.join(normalized)


def read_pom_version(root):
    pom = root / 'pom.xml'
    if not pom.is_file():
        raise ValueError(f'Missing {pom}; pass --version explicitly.')
    version = ET.parse(pom).getroot().findtext('{http://maven.apache.org/POM/4.0.0}version')
    if not version or not re.fullmatch(r'[A-Za-z0-9][A-Za-z0-9.\-]*', version):
        raise ValueError('Missing or unsafe Maven project version in pom.xml.')
    return version


def resolve_date(date_arg):
    if not date_arg:
        return 'Unreleased'
    if date_arg.lower() == 'today':
        epoch = os.environ.get('SOURCE_DATE_EPOCH')
        if epoch is not None:
            dt = datetime.fromtimestamp(int(epoch), tz=timezone.utc)
        else:
            dt = datetime.now(timezone.utc)
        return f'{dt.strftime("%b")} {dt.day}, {dt.year}'
    return date_arg.strip()


def _strip_leading_header_comment(content):
    stripped = content.lstrip('\ufeff')
    if stripped.startswith('<!--'):
        end = stripped.find('-->')
        if end != -1:
            return stripped[end + 3:].lstrip('\r\n')
    return stripped.lstrip('\r\n')


def _render_grouped_sections(grouped):
    blocks = []
    for category, heading in CATEGORIES:
        entries = grouped.get(category)
        if entries:
            blocks.append(f'## {heading}\n\n' + '\n'.join(entries))
    return '\n\n'.join(blocks)


def _merge_into_existing_version_body(body, grouped, flat):
    """Merge new fragment entries into an existing version section without losing prior content."""
    if flat:
        flat_entries = [entry for category, _ in CATEGORIES for entry in grouped.get(category, ())]
        if not flat_entries:
            return body.strip()
        new_block = '\n'.join(flat_entries)
        existing = body.strip()
        return f'{new_block}\n{existing}' if existing else new_block

    existing = body.strip()
    if not existing:
        return _render_grouped_sections(grouped)

    # Split existing body into an optional intro (before any `## `) and ordered `## ` subsections.
    subsection_pattern = re.compile(r'(?m)^##\s+(.+?)\s*$')
    matches = list(subsection_pattern.finditer(existing))
    if not matches:
        # Existing section has only flat bullets (e.g. pre-migration 0.6.2 entries).
        # Keep them at the top so they are never visually placed under an unrelated `##` heading.
        grouped_block = _render_grouped_sections(grouped)
        return f'{existing}\n\n{grouped_block}' if grouped_block else existing

    intro = existing[:matches[0].start()].strip()
    subsections = []
    index_by_title = {}
    for idx, match in enumerate(matches):
        title = match.group(1).strip()
        start = match.end()
        end = matches[idx + 1].start() if idx + 1 < len(matches) else len(existing)
        section_body = existing[start:end].strip()
        index_by_title[title] = len(subsections)
        subsections.append([title, section_body])

    for category, title in CATEGORIES:
        entries = grouped.get(category)
        if not entries:
            continue
        entries_block = '\n'.join(entries)
        if title in index_by_title:
            slot = subsections[index_by_title[title]]
            slot[1] = f'{entries_block}\n{slot[1]}' if slot[1] else entries_block
        else:
            index_by_title[title] = len(subsections)
            subsections.append([title, entries_block])

    parts = []
    if intro:
        parts.append(intro)
    for title, section_body in subsections:
        parts.append(f'## {title}\n\n{section_body}' if section_body else f'## {title}')
    return '\n\n'.join(parts)


def assemble_changes_md(existing_content, version, date_str, grouped, flat=False):
    """Return the updated CHANGES.md text with grouped fragments inserted."""
    body_without_comment = _strip_leading_header_comment(existing_content).replace('\r\n', '\n')
    new_heading = f'# chocosolver version {version}, {date_str}'

    heading_matches = list(re.finditer(r'(?m)^#\s+chocosolver\s+version\s+.*$', body_without_comment))
    if heading_matches:
        first_match = heading_matches[0]
        parsed = VERSION_HEADING_PATTERN.match(first_match.group(0))
        if parsed and parsed.group(1) == version:
            section_start = first_match.end()
            section_end = heading_matches[1].start() if len(heading_matches) > 1 else len(body_without_comment)
            existing_section_body = body_without_comment[section_start:section_end]
            rest = body_without_comment[section_end:].lstrip('\n')
            merged_body = _merge_into_existing_version_body(existing_section_body, grouped, flat)
            rebuilt = f'{new_heading}\n\n{merged_body}\n' if merged_body else f'{new_heading}\n'
            if rest:
                rebuilt += '\n' + rest.rstrip('\n') + '\n'
            return CHANGES_HEADER_COMMENT + rebuilt

    if flat:
        flat_entries = [entry for category, _ in CATEGORIES for entry in grouped.get(category, ())]
        new_body = '\n'.join(flat_entries)
    else:
        new_body = _render_grouped_sections(grouped)

    new_section = f'{new_heading}\n\n{new_body}\n' if new_body else f'{new_heading}\n'
    remainder = body_without_comment.strip('\n')
    if remainder:
        return CHANGES_HEADER_COMMENT + new_section + '\n' + remainder + '\n'
    return CHANGES_HEADER_COMMENT + new_section


def list_fragment_files_in_dir(root):
    fragments_dir = root / FRAGMENTS_DIR
    if not fragments_dir.is_dir():
        return []
    files = []
    for path in sorted(fragments_dir.rglob('*'), key=lambda p: natural_key(p.as_posix())):
        if path.is_dir():
            continue
        rel = path.relative_to(root).as_posix()
        if is_ignored_fragment_path(rel):
            continue
        files.append((rel, path))
    return files


def list_fragment_files_at_rev(root, rev):
    result = git(root, 'ls-tree', '-r', '--name-only', rev, '--', FRAGMENTS_DIR, check=False)
    if result.returncode != 0:
        return []
    files = []
    for raw in result.stdout.splitlines():
        rel = raw.strip()
        if not rel or is_ignored_fragment_path(rel):
            continue
        files.append(rel)
    return sorted(files, key=natural_key)


def read_file_at_rev(root, rev, rel_posix):
    result = git(root, 'show', f'{rev}:{rel_posix}', check=True)
    return result.stdout


def parse_name_status(output):
    changes = {}
    for line in output.splitlines():
        if not line.strip():
            continue
        parts = line.split('\t')
        status = parts[0][0]
        if status in ('R', 'C') and len(parts) >= 3:
            changes[parts[1]] = 'D'
            changes[parts[2]] = 'A'
        elif len(parts) >= 2:
            changes[parts[1]] = status
    return changes


def default_base_ref(root):
    for candidate in (
        '@{upstream}',
        'upstream/HEAD',
        'origin/HEAD',
        'upstream/master',
        'origin/master',
        'master',
        'main',
    ):
        probe = git(root, 'rev-parse', '--verify', '--quiet', candidate, check=False)
        if probe.returncode == 0:
            return candidate
    raise RuntimeError('Could not determine a default git base ref; pass --base <ref>.')


def detect_pr_diff(root, base, head=None, github_event=None):
    """Return (changes_dict, read_content_fn, list_remaining_fragments_fn, base_display)."""
    if github_event is not None:
        base_sha = github_event['pull_request']['base']['sha']
        head_sha = github_event['pull_request']['head']['sha']
        base_ref = github_event['pull_request']['base']['ref']
        # On GitHub Actions `pull_request`, HEAD is normally the synthetic merge commit
        # whose first parent is base_sha. Diffing HEAD^1..HEAD checks the exact merged PR.
        has_second_parent = git(root, 'rev-parse', '--verify', '--quiet', 'HEAD^2', check=False).returncode == 0
        first_parent = git(root, 'rev-parse', '--verify', '--quiet', 'HEAD^1', check=False).stdout.strip()
        second_parent = git(root, 'rev-parse', '--verify', '--quiet', 'HEAD^2', check=False).stdout.strip()
        if has_second_parent and (first_parent == base_sha or second_parent == head_sha):
            diff_out = git(root, 'diff', '--name-status', '--no-renames', 'HEAD^1', 'HEAD').stdout
            return (
                parse_name_status(diff_out),
                lambda rel: (root / rel).read_text(encoding='utf-8'),
                lambda: [rel for rel, _ in list_fragment_files_in_dir(root)],
                base_ref,
            )
        diff_out = git(root, 'diff', '--name-status', '--no-renames', f'{base_sha}...{head_sha}').stdout
        return (
            parse_name_status(diff_out),
            lambda rel: read_file_at_rev(root, head_sha, rel),
            lambda: list_fragment_files_at_rev(root, head_sha),
            base_ref,
        )

    base_ref = base or default_base_ref(root)
    if head is not None:
        diff_out = git(root, 'diff', '--name-status', '--no-renames', f'{base_ref}...{head}').stdout
        return (
            parse_name_status(diff_out),
            lambda rel: read_file_at_rev(root, head, rel),
            lambda: list_fragment_files_at_rev(root, head),
            base_ref,
        )

    # Local working-tree mode: include committed, staged, unstaged, and untracked fragments.
    merge_base = git(root, 'merge-base', base_ref, 'HEAD').stdout.strip()
    diff_out = git(root, 'diff', '--name-status', '--no-renames', merge_base).stdout
    changes = parse_name_status(diff_out)
    untracked = git(root, 'ls-files', '--others', '--exclude-standard', '--', FRAGMENTS_DIR, check=False)
    for line in untracked.stdout.splitlines():
        rel = line.strip()
        if rel:
            changes[rel] = 'A'
    return (
        changes,
        lambda rel: (root / rel).read_text(encoding='utf-8'),
        lambda: [rel for rel, _ in list_fragment_files_in_dir(root)],
        base_ref,
    )


def check_pr(root, base=None, head=None, base_ref=None, head_ref=None, labels=(), release=False, github_event=None):
    """Evaluate PR changelog rules and return (ok, errors, notes)."""
    normalized_labels = {label.strip().lower() for label in labels if label.strip()}
    if github_event is not None:
        pr = github_event.get('pull_request')
        if not pr:
            raise ValueError('GitHub event payload does not contain a pull_request object.')
        base_ref = base_ref or pr['base']['ref']
        head_ref = head_ref or pr['head']['ref']
        normalized_labels |= {
            label['name'].strip().lower()
            for label in pr.get('labels', [])
            if isinstance(label, dict) and label.get('name')
        }
    else:
        if head_ref is None:
            head_ref = git(root, 'rev-parse', '--abbrev-ref', 'HEAD', check=False).stdout.strip()
        if base_ref is None and base:
            base_ref = base.rsplit('/', 1)[-1]

    changes, read_content, list_remaining, base_display = detect_pr_diff(
        root, base=base, head=head, github_event=github_event
    )

    is_release_pr = (
        release
        or bool(normalized_labels & RELEASE_LABELS)
        or (base_ref == 'master' and bool(head_ref) and head_ref.startswith('release-'))
    )
    skip_changelog = bool(normalized_labels & SKIP_LABELS)

    errors = []
    notes = []
    added_fragments = []
    deleted_fragments = []
    touched_fragments = []

    for rel, status in sorted(changes.items()):
        if not rel.startswith(FRAGMENTS_DIR + '/'):
            continue
        if is_ignored_fragment_path(rel):
            continue
        if status == 'D':
            deleted_fragments.append(rel)
            continue
        touched_fragments.append((rel, status))
        if status == 'A':
            added_fragments.append(rel)

    for rel, _ in touched_fragments:
        try:
            content = read_content(rel)
            validate_fragment(rel, content)
        except (ValueError, UnicodeDecodeError, OSError) as exc:
            errors.append(str(exc))

    if is_release_pr:
        remaining = list_remaining()
        if remaining:
            errors.append(
                'Release PR cannot merge while unreleased fragments remain in '
                f"{FRAGMENTS_DIR}/: {', '.join(remaining)}.\n"
                'Fix: run `python3 release/changelog.py build --date "<Month Day, Year>"` '
                'to merge them into CHANGES.md and remove the fragment files.'
            )
        else:
            notes.append('Release PR verified: no unreleased fragments remain in changelog.d/.')
        return (not errors), errors, notes

    if CHANGES_FILE in changes:
        errors.append(
            f'Do not edit {CHANGES_FILE} directly in regular pull requests (it causes merge conflicts).\n'
            'Fix:\n'
            f'  1. Move your entry into a new file `{FRAGMENTS_DIR}/<slug>.<category>.md`\n'
            f"     Valid categories: {', '.join(CATEGORY_NAMES)}\n"
            f'  2. Restore {CHANGES_FILE}: `git checkout $(git merge-base HEAD {base_display}) -- {CHANGES_FILE}`\n'
            f'  3. Verify locally: `python3 release/changelog.py check --base {base_display}`\n'
            '  (If this is a release-preparation PR, add the `release` label.)'
        )

    if deleted_fragments:
        errors.append(
            f'Regular pull requests must not delete existing changelog fragments: '
            f"{', '.join(deleted_fragments)}.\n"
            'Fragments are deleted automatically before release by `python3 release/changelog.py build` '
            '(add the `release` label if this is a release-preparation PR).'
        )

    if not skip_changelog and not added_fragments:
        errors.append(
            f'Missing changelog fragment in `{FRAGMENTS_DIR}/`.\n'
            'Fix:\n'
            f'  1. Add a file `{FRAGMENTS_DIR}/<issue-or-slug>.<category>.md` with a concise '
            'user-facing summary of your change.\n'
            f"     Valid categories: {', '.join(CATEGORY_NAMES)}\n"
            f'     Example file: `{FRAGMENTS_DIR}/189-decimal-diagnostic.frontend.md`\n'
            '     (You do not need to include the PR number; release assembly links it automatically.)\n'
            f'  2. Verify locally: `python3 release/changelog.py check --base {base_display}`\n'
            '  (For purely internal changes with no user-visible impact, a maintainer may add '
            'the `no-changelog` label.)'
        )
    elif skip_changelog and not added_fragments:
        notes.append('Changelog fragment skipped due to `no-changelog` label.')
    elif added_fragments and not errors:
        notes.append(f"Validated changelog fragment(s): {', '.join(added_fragments)}")

    return (not errors), errors, notes


def write_step_summary(summary_path, ok, errors, notes):
    if not summary_path:
        return
    lines = ['## Changelog Check', '']
    if ok:
        lines.append('Passed.')
        for note in notes:
            lines.append(f'- {note}')
    else:
        lines.append('Failed:')
        for error in errors:
            lines.append('')
            lines.append('```text')
            lines.append(error)
            lines.append('```')
    lines.append('')
    with Path(summary_path).open('a', encoding='utf-8', newline='\n') as handle:
        handle.write('\n'.join(lines))


def cmd_lint(args):
    root = args.root.resolve()
    files = list_fragment_files_in_dir(root)
    errors = []
    for rel, path in files:
        try:
            validate_fragment(rel, path.read_text(encoding='utf-8'))
        except (ValueError, UnicodeDecodeError, OSError) as exc:
            errors.append(str(exc))
    if errors:
        for error in errors:
            print(f'ERROR: {error}', file=sys.stderr)
        return 1
    print(f'Validated {len(files)} changelog fragment(s) in {FRAGMENTS_DIR}/.')
    return 0


def cmd_check(args):
    root = args.root.resolve()
    github_event = None
    if args.github_event:
        github_event = json.loads(Path(args.github_event).read_text(encoding='utf-8'))
    ok, errors, notes = check_pr(
        root,
        base=args.base,
        head=args.head,
        base_ref=args.base_ref,
        head_ref=args.head_ref,
        labels=args.label,
        release=args.release,
        github_event=github_event,
    )
    summary_path = args.summary_file
    if summary_path is None and args.github_event:
        summary_path = os.environ.get('GITHUB_STEP_SUMMARY')
    write_step_summary(summary_path, ok, errors, notes)
    if not ok:
        for error in errors:
            print(f'ERROR: {error}\n', file=sys.stderr)
        return 1
    for note in notes:
        print(note)
    return 0


def cmd_build(args):
    root = args.root.resolve()
    version = args.version or read_pom_version(root)
    date_str = resolve_date(args.date)
    files = list_fragment_files_in_dir(root)

    grouped = {category: [] for category in CATEGORY_NAMES}
    validated_paths = []
    errors = []
    for rel, path in files:
        try:
            _, category, cleaned = validate_fragment(rel, path.read_text(encoding='utf-8'))
        except (ValueError, UnicodeDecodeError, OSError) as exc:
            errors.append(str(exc))
            continue
        pr_number = None if args.no_git_pr_links else detect_pr_number(root, rel)
        grouped[category].append(format_entry(cleaned, pr_number=pr_number, repo_url=args.repo_url))
        validated_paths.append(path)

    if errors:
        for error in errors:
            print(f'ERROR: {error}', file=sys.stderr)
        return 1

    if not validated_paths and args.require_fragments:
        print(f'ERROR: No changelog fragments found in {FRAGMENTS_DIR}/.', file=sys.stderr)
        return 1

    changes_path = root / CHANGES_FILE
    existing = changes_path.read_text(encoding='utf-8') if changes_path.is_file() else ''
    updated = assemble_changes_md(existing, version, date_str, grouped, flat=args.flat)

    if args.dry_run:
        sys.stdout.write(updated)
        return 0

    if not validated_paths and updated == existing.replace('\r\n', '\n'):
        print(f'No fragments in {FRAGMENTS_DIR}/ and {CHANGES_FILE} is already up to date.')
        return 0

    changes_path.write_text(updated, encoding='utf-8', newline='\n')
    removed = 0
    if not args.keep_fragments:
        for path in validated_paths:
            path.unlink()
            removed += 1
    print(
        f'Updated {CHANGES_FILE} for version {version} ({date_str}) from '
        f'{len(validated_paths)} fragment(s) (removed {removed}).'
    )
    return 0


def build_parser():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--root', type=Path, default=ROOT, help='Repository root directory.')
    subparsers = parser.add_subparsers(dest='command', required=True)

    lint_parser = subparsers.add_parser('lint', help='Validate all fragments currently in changelog.d/.')
    lint_parser.set_defaults(func=cmd_lint)

    check_parser = subparsers.add_parser('check', help='Verify PR changelog rules against a base ref.')
    check_parser.add_argument('--base', help='Base git ref/commit to diff against.')
    check_parser.add_argument('--head', help='Head git ref/commit (omit locally to include working tree).')
    check_parser.add_argument('--base-ref', help='Target branch name (e.g. master, release-0-6-2).')
    check_parser.add_argument('--head-ref', help='Source branch name (e.g. release-0-6-2).')
    check_parser.add_argument('--label', action='append', default=[], help='PR label (repeatable).')
    check_parser.add_argument('--release', action='store_true', help='Treat this PR as a release PR.')
    check_parser.add_argument('--github-event', help='Path to GitHub Actions pull_request event JSON.')
    check_parser.add_argument('--summary-file', help='Optional Markdown step summary output path.')
    check_parser.set_defaults(func=cmd_check)

    build_parser_cmd = subparsers.add_parser(
        'build', help='Assemble changelog.d/ fragments into CHANGES.md and remove them.'
    )
    build_parser_cmd.add_argument('--version', help='Release version (defaults to pom.xml version).')
    build_parser_cmd.add_argument(
        '--date', default='Unreleased',
        help='Release date string (e.g. "Dec 30, 2026"), "today", or "Unreleased".',
    )
    build_parser_cmd.add_argument('--flat', action='store_true', help='Emit flat bullets without ## headings.')
    build_parser_cmd.add_argument('--dry-run', action='store_true', help='Print updated CHANGES.md without writing.')
    build_parser_cmd.add_argument('--keep-fragments', action='store_true', help='Keep files in changelog.d/.')
    build_parser_cmd.add_argument('--no-git-pr-links', action='store_true', help='Skip git log PR auto-linking.')
    build_parser_cmd.add_argument('--require-fragments', action='store_true', help='Fail if no fragments exist.')
    build_parser_cmd.add_argument('--repo-url', default=DEFAULT_REPO_URL, help='GitHub repository base URL.')
    build_parser_cmd.set_defaults(func=cmd_build)

    return parser


def main(argv=None):
    parser = build_parser()
    args = parser.parse_args(argv)
    try:
        return args.func(args)
    except (RuntimeError, ValueError) as exc:
        print(f'ERROR: {exc}', file=sys.stderr)
        return 1


if __name__ == '__main__':
    raise SystemExit(main())
