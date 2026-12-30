"""Rewrite and verify links in Markdown documentation packaged into a release bundle.

Packaged documentation keeps the repository as its single source of truth:
- Relative links to files that are also packaged in the bundle stay relative and are adjusted
  whenever a source file or target file is renamed or moved in the bundle (e.g. README.md ->
  clafersg-README.md, release/README.md -> README.md).
- Relative links to files or directories that stay in the repository are rewritten to GitHub
  blob/tree URLs at the matching release revision (e.g. tag 0.6.2).
- Assembly fails if a relative link points to a missing repository target or if any packaged
  Markdown file retains an unresolved relative link or broken local heading anchor.
"""
from pathlib import Path
import html
import posixpath
import re
import unicodedata
import urllib.parse

SCHEME_RE = re.compile(r'^[A-Za-z][A-Za-z0-9+.-]*:')
FENCE_OPEN_RE = re.compile(r'^\s{0,3}(`{3,}|~{3,})')
ATX_HEADING_RE = re.compile(r'^\s{0,3}(#{1,6})(?:[ \t]+(.*?))?[ \t]*$')
SETEXT_UNDERLINE_RE = re.compile(r'^\s{0,3}(=+|-+)[ \t]*$')
REF_DEF_RE = re.compile(
    r'^(?P<prefix>\s{0,3}\[(?:\\.|[^\]\\])+\]:[ \t]*)'
    r'(?:<(?P<angle>[^>\n]+)>|(?P<bare>[^\s]+))'
    r'(?P<suffix>.*)$'
)
HTML_ATTR_RE = re.compile(
    r'(?i)(<\s*(?:a|img)\b[^>]*?\b(?:href|src)\s*=\s*)(["\'])([^"\']+)(\2)'
)
HTML_ANCHOR_RE = re.compile(r'(?i)\b(?:id|name)\s*=\s*(["\'])([^"\']+)\1')
VERSION_HEADING_RE = re.compile(r'^\s*#\s+.*\bversion\s+([^\s,]+)', re.IGNORECASE)
DOC_REF_RE = re.compile(r'^[A-Za-z0-9][A-Za-z0-9._/\-]*$')


def validate_doc_ref(doc_ref):
    """Ensure a Git ref used in rewritten GitHub URLs is well-formed and path-safe."""
    if (not doc_ref or not DOC_REF_RE.fullmatch(doc_ref)
            or '..' in doc_ref or '//' in doc_ref or doc_ref.endswith('/')):
        raise ValueError('Unsafe or invalid documentation revision ref: ' + repr(doc_ref))
    return doc_ref


def is_external_target(target):
    return bool(SCHEME_RE.match(target)) or target.startswith('//')


def _strip_heading_markdown(text):
    """Remove inline Markdown syntax from a heading before GitHub-style slugging."""
    text = re.sub(r'[ \t]+#+[ \t]*$', '', text.strip())
    text = re.sub(r'!?\[([^\]]*)\]\([^)]*\)', r'\1', text)
    text = re.sub(r'!?\[([^\]]*)\]\[[^\]]*\]', r'\1', text)
    text = re.sub(r'<[^>]+>', '', text)
    text = html.unescape(text)
    text = text.replace('`', '')
    return text


def github_slug(heading):
    """Compute the GitHub Flavored Markdown anchor slug for a heading."""
    cleaned = _strip_heading_markdown(heading).lower()
    chars = []
    for ch in cleaned:
        if ch in (' ', '-', '_'):
            chars.append(ch)
        else:
            category = unicodedata.category(ch)
            if category and category[0] in ('L', 'N', 'M'):
                chars.append(ch)
    return ''.join(chars).replace(' ', '-')


def _fence_transition(line, fence):
    """Track fenced code blocks (backticks or tildes); return (new_fence, is_fence_line)."""
    if fence is None:
        match = FENCE_OPEN_RE.match(line)
        if match:
            token = match.group(1)
            # Backtick info strings cannot contain backticks (CommonMark).
            if token[0] == '`' and '`' in line[match.end():]:
                return None, False
            return (token[0], len(token)), True
        return None, False
    char, length = fence
    if re.match(r'^\s{0,3}' + re.escape(char) + r'{' + str(length) + r',}[ \t]*$', line):
        return None, True
    return fence, False


def extract_anchors(markdown_text):
    """Return the set of GitHub-style heading slugs and explicit HTML anchors in a document."""
    anchors = set()
    counts = {}
    fence = None
    lines = markdown_text.splitlines()
    previous_text = None

    def register_heading(raw_heading):
        base = github_slug(raw_heading)
        if not base:
            return
        seen = counts.get(base, 0)
        counts[base] = seen + 1
        anchors.add(base if seen == 0 else f'{base}-{seen}')

    for line in lines:
        fence, is_fence = _fence_transition(line, fence)
        if is_fence or fence is not None:
            previous_text = None
            continue
        atx = ATX_HEADING_RE.match(line)
        if atx:
            heading_text = atx.group(2) or ''
            if heading_text and not re.fullmatch(r'#+', heading_text.strip()):
                register_heading(heading_text)
            previous_text = None
        elif previous_text is not None and SETEXT_UNDERLINE_RE.match(line):
            register_heading(previous_text)
            previous_text = None
        else:
            stripped = line.strip()
            if stripped and not stripped.startswith(('>', '-', '*', '+', '|')):
                previous_text = stripped
            else:
                previous_text = None
        for match in HTML_ANCHOR_RE.finditer(_mask_inline_code(line)):
            anchor = match.group(2).strip()
            if anchor:
                anchors.add(anchor)
                anchors.add(anchor.lower())
    return anchors


def _skip_inline_code(line, start):
    """If line[start] opens a closed inline code span, return index after closing backticks."""
    end = start
    while end < len(line) and line[end] == '`':
        end += 1
    tick_len = end - start
    pos = end
    while pos < len(line):
        if line[pos] == '`':
            close_end = pos
            while close_end < len(line) and line[close_end] == '`':
                close_end += 1
            if close_end - pos == tick_len:
                return close_end
            pos = close_end
        else:
            pos += 1
    return end


def _mask_inline_code(line):
    """Replace closed inline code spans with spaces of equal length."""
    out = []
    i = 0
    while i < len(line):
        if line[i] == '`':
            nxt = _skip_inline_code(line, i)
            if nxt > i and line[nxt - 1] == '`' and nxt - i >= 2:
                out.append(' ' * (nxt - i))
            else:
                out.append(line[i:nxt])
            i = nxt
        else:
            out.append(line[i])
            i += 1
    return ''.join(out)


def _find_bracket_end(line, open_idx):
    """Find the matching ']' for '[' at open_idx, respecting escapes and inline code."""
    depth = 1
    i = open_idx + 1
    while i < len(line):
        ch = line[i]
        if ch == '\\' and i + 1 < len(line):
            i += 2
            continue
        if ch == '`':
            i = _skip_inline_code(line, i)
            continue
        if ch == '[':
            depth += 1
        elif ch == ']':
            depth -= 1
            if depth == 0:
                return i
        i += 1
    return -1


def _parse_inline_destination(line, open_paren):
    """Parse (dest [title]) starting at '('.

    Returns (target_start, target_end, target_text, close_paren, angle_bracketed) or None.
    """
    n = len(line)
    i = open_paren + 1
    while i < n and line[i] in (' ', '\t'):
        i += 1
    if i >= n or line[i] == ')':
        return None
    if line[i] == '<':
        target_start = i + 1
        j = target_start
        while j < n and line[j] != '>':
            if line[j] == '\\' and j + 1 < n:
                j += 2
                continue
            j += 1
        if j >= n:
            return None
        target_end = j
        target_text = line[target_start:target_end]
        k = j + 1
        angle = True
    else:
        target_start = i
        j = i
        paren_depth = 0
        while j < n:
            ch = line[j]
            if ch == '\\' and j + 1 < n:
                j += 2
                continue
            if ch in (' ', '\t'):
                break
            if ch == '(':
                paren_depth += 1
            elif ch == ')':
                if paren_depth == 0:
                    break
                paren_depth -= 1
            j += 1
        target_end = j
        target_text = line[target_start:target_end]
        if not target_text:
            return None
        k = j
        angle = False
    while k < n and line[k] in (' ', '\t'):
        k += 1
    if k < n and line[k] in ('"', "'", '('):
        close_quote = ')' if line[k] == '(' else line[k]
        k += 1
        while k < n and line[k] != close_quote:
            if line[k] == '\\' and k + 1 < n:
                k += 2
                continue
            k += 1
        if k >= n:
            return None
        k += 1
        while k < n and line[k] in (' ', '\t'):
            k += 1
    if k >= n or line[k] != ')':
        return None
    return target_start, target_end, target_text, k, angle


def _transform_line_links(line, lineno, replacer):
    """Apply replacer(lineno, target) -> new_target to every non-code link on a single line."""
    ref_match = REF_DEF_RE.match(line)
    if ref_match:
        angle = ref_match.group('angle')
        target = angle if angle is not None else ref_match.group('bare')
        new_target = replacer(lineno, target)
        formatted = f'<{new_target}>' if angle is not None else new_target
        return ref_match.group('prefix') + formatted + ref_match.group('suffix')

    out = []
    i = 0
    n = len(line)
    while i < n:
        ch = line[i]
        if ch == '\\' and i + 1 < n:
            out.append(line[i:i + 2])
            i += 2
            continue
        if ch == '`':
            nxt = _skip_inline_code(line, i)
            out.append(line[i:nxt])
            i = nxt
            continue
        if ch == '[':
            close_bracket = _find_bracket_end(line, i)
            if close_bracket != -1 and close_bracket + 1 < n and line[close_bracket + 1] == '(':
                parsed = _parse_inline_destination(line, close_bracket + 1)
                if parsed is not None:
                    t_start, t_end, target, close_paren, _ = parsed
                    new_target = replacer(lineno, target)
                    out.append(line[i:t_start])
                    out.append(new_target)
                    out.append(line[t_end:close_paren + 1])
                    i = close_paren + 1
                    continue
        if ch == '<':
            html_match = HTML_ATTR_RE.match(line, i)
            if html_match:
                new_target = replacer(lineno, html_match.group(3))
                out.append(html_match.group(1) + html_match.group(2) + new_target + html_match.group(4))
                i = html_match.end()
                continue
        out.append(ch)
        i += 1
    return ''.join(out)


def rewrite_markdown_links(markdown_text, source_rel, dest_rel, packaged_sources, repo_root, repo_url, doc_ref):
    """Rewrite relative links in a Markdown document being packaged into a release bundle.

    - Links to files in ``packaged_sources`` become relative paths between bundled destinations.
    - Links to non-packaged files/directories that exist in ``repo_root`` become pinned GitHub
      ``blob/<doc_ref>/...`` or ``tree/<doc_ref>/...`` URLs.
    - Links to missing repository paths or paths escaping the repository raise ``ValueError``.
    """
    doc_ref = validate_doc_ref(doc_ref)
    repo_url = repo_url.rstrip('/')
    repo_root = Path(repo_root).resolve()
    source_dir = posixpath.dirname(source_rel)
    dest_dir = posixpath.dirname(dest_rel)

    def replace_target(lineno, raw_target):
        if is_external_target(raw_target):
            return raw_target
        path_part, has_hash, fragment = raw_target.partition('#')
        if not path_part:
            return raw_target
        if path_part.startswith('/'):
            raise ValueError(
                f'{source_rel}:{lineno}: root-relative link {raw_target!r} is not supported; '
                'use a relative path'
            )
        decoded_path = urllib.parse.unquote(path_part)
        joined = posixpath.join(source_dir, decoded_path) if source_dir else decoded_path
        repo_rel = posixpath.normpath(joined)
        if repo_rel == '..' or repo_rel.startswith('../'):
            raise ValueError(
                f'{source_rel}:{lineno}: relative link escapes repository root: {raw_target!r}'
            )
        suffix = ('#' + fragment) if has_hash else ''
        if repo_rel in packaged_sources:
            dest_target = packaged_sources[repo_rel]
            rel_target = posixpath.relpath(dest_target, dest_dir or '.')
            return urllib.parse.quote(rel_target, safe='/') + suffix

        candidate = repo_root if repo_rel == '.' else repo_root.joinpath(*repo_rel.split('/'))
        if candidate.is_file():
            return f'{repo_url}/blob/{doc_ref}/{urllib.parse.quote(repo_rel, safe="/")}{suffix}'
        if candidate.is_dir():
            if repo_rel == '.':
                return f'{repo_url}/tree/{doc_ref}{suffix}'
            return f'{repo_url}/tree/{doc_ref}/{urllib.parse.quote(repo_rel, safe="/")}{suffix}'
        raise ValueError(
            f'{source_rel}:{lineno}: relative link target does not exist in repository: '
            f'{raw_target!r} (resolved to {repo_rel})'
        )

    lines = markdown_text.splitlines(keepends=True)
    result = []
    fence = None
    for lineno, raw_line in enumerate(lines, 1):
        line_ending = ''
        if raw_line.endswith('\r\n'):
            line, line_ending = raw_line[:-2], '\n'
        elif raw_line.endswith('\n'):
            line, line_ending = raw_line[:-1], '\n'
        elif raw_line.endswith('\r'):
            line, line_ending = raw_line[:-1], '\n'
        else:
            line = raw_line
        fence, is_fence = _fence_transition(line, fence)
        if is_fence or fence is not None:
            result.append(line + line_ending)
        else:
            result.append(_transform_line_links(line, lineno, replace_target) + line_ending)
    return ''.join(result)


def verify_bundle_docs(bundle_root, *, version=None):
    """Verify every relative link and local anchor in packaged Markdown files resolves in bundle_root.

    For historical release sections inside ``CHANGES.md`` (or ``*-CHANGES.md``) whose heading
    version differs from ``version``, relative file paths are still strictly verified while
    legacy section anchors are tolerated.
    """
    bundle_root = Path(bundle_root).resolve()
    all_files = {
        path.relative_to(bundle_root).as_posix()
        for path in bundle_root.rglob('*')
        if path.is_file()
    }
    md_files = sorted(
        (rel, bundle_root.joinpath(*rel.split('/')))
        for rel in all_files
        if rel.endswith('.md')
    )
    texts = {rel: path.read_text(encoding='utf-8') for rel, path in md_files}
    anchors_by_file = {rel: extract_anchors(text) for rel, text in texts.items()}
    errors = []

    for rel, text in texts.items():
        is_changelog = Path(rel).name == 'CHANGES.md' or Path(rel).name.endswith('-CHANGES.md')
        current_changelog_version = None
        rel_dir = posixpath.dirname(rel)
        fence = None

        for lineno, line in enumerate(text.splitlines(), 1):
            fence, is_fence = _fence_transition(line, fence)
            if is_fence or fence is not None:
                continue
            if is_changelog:
                ver_match = VERSION_HEADING_RE.match(line)
                if ver_match:
                    current_changelog_version = ver_match.group(1)

            check_anchors = not (
                is_changelog
                and version is not None
                and current_changelog_version is not None
                and current_changelog_version != version
            )

            def check_target(line_no, raw_target):
                if is_external_target(raw_target):
                    return raw_target
                path_part, has_hash, fragment = raw_target.partition('#')
                if not path_part:
                    if has_hash and check_anchors:
                        frag = urllib.parse.unquote(fragment).lower()
                        if frag not in anchors_by_file[rel]:
                            errors.append(
                                f'{rel}:{line_no}: broken anchor {raw_target!r} (no matching heading in {rel})'
                            )
                    return raw_target
                if path_part.startswith('/'):
                    errors.append(
                        f'{rel}:{line_no}: absolute link path cannot resolve in packaged bundle: {raw_target!r}'
                    )
                    return raw_target
                decoded_path = urllib.parse.unquote(path_part)
                joined = posixpath.join(rel_dir, decoded_path) if rel_dir else decoded_path
                target_rel = posixpath.normpath(joined)
                if target_rel in ('.', '..') or target_rel.startswith('../'):
                    errors.append(
                        f'{rel}:{line_no}: relative link escapes bundle root: {raw_target!r}'
                    )
                    return raw_target
                if target_rel not in all_files:
                    errors.append(
                        f'{rel}:{line_no}: unresolved relative link {raw_target!r} '
                        f'(missing {target_rel} in bundle)'
                    )
                    return raw_target
                if has_hash and check_anchors and target_rel in anchors_by_file:
                    frag = urllib.parse.unquote(fragment).lower()
                    if frag not in anchors_by_file[target_rel]:
                        errors.append(
                            f'{rel}:{line_no}: broken anchor in link {raw_target!r} '
                            f'(no matching heading #{frag} in {target_rel})'
                        )
                return raw_target

            _transform_line_links(line, lineno, check_target)

    if errors:
        raise ValueError(
            'Broken documentation link(s) in packaged bundle:\n'
            + '\n'.join('  ' + err for err in errors)
        )
