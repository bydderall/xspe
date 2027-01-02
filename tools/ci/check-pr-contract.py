#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""check-pr-contract.py - enforce the pull request sign-off contract from .github/PULL_REQUEST_TEMPLATE.md.

Checks a PR description against the repository's PR template so pull requests cannot pass CI without:
  - Non-empty Summary, Verification (with concrete commands/results), and Unverified / Skipped sections
  - Every required checklist item from .github/PULL_REQUEST_TEMPLATE.md present and signed off (- [x])
  - Zero unchecked checkboxes (- [ ]) anywhere outside fenced code blocks
  - A concrete justification for any N/A sign-off (and rejecting N/A on unconditional items)
  - The compiler of the kit and of the build's tools (#6851): `Compiler: xcc`, or another one with its version and what it compiled
    or why xcc did not, `Compiler: clang 23.1.6 (the tools)`, or `Compiler: none (WHY)`. A pull request opened before COMPILER_LINE_SINCE is warned.

Warns, and never fails, when the body has not exactly one line that says what the pull request is in the plan (#6078):
`Plan: closes #N`, `Plan: part of #N`, `Feature: #N, extends FORM` or `Small: REASON`.

Usage:
  tools/ci/check-pr-contract.py --body-file PATH [--template PATH] [--summary-file PATH]
  tools/ci/check-pr-contract.py --event-path PATH [--template PATH] [--summary-file PATH]
"""

import argparse
import json
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DEFAULT_TEMPLATE = ROOT / '.github' / 'PULL_REQUEST_TEMPLATE.md'

UNCONDITIONAL_ITEMS = frozenset()

# What a pull request is in the plan, the pinned issue #6078. GitHub closes N by "closes #N" when it lands on main.
PLAN_KIND_RE = re.compile(r'^\s*(?:[-*+]\s+)?(?:\*\*)?(Plan|Feature|Small)(?:\*\*)?:', re.IGNORECASE)
PLAN_LINE_RE = re.compile(
    r'^\s*(?:[-*+]\s+)?(?:\*\*)?(?:Plan(?:\*\*)?:(?:\*\*)?\s+(?:closes|part\s+of)\s+#\d+'
    r'|Feature(?:\*\*)?:(?:\*\*)?\s+(?:closes\s+)?#\d+,\s+extends\s+\S+'
    r'|Small(?:\*\*)?:(?:\*\*)?\s+\S+\s+\S+)',
    re.IGNORECASE,
)
PLAN_GROUP_RE = re.compile(r'\bplan group\b', re.IGNORECASE)  # it carries other pull requests, each with its own line

# What compiled the kit and the build's tools for the results in the body (#6851). Asked of a pull request opened since
# this moment (GitHub's created_at, UTC); an older one gets a warning, so that no open one turns red by itself.
COMPILER_LINE_SINCE = '2027-01-02T00:00:00Z'
COMPILER_LINE_RE = re.compile(r'^\s*(?:[-*+]\s+)?compilers?:\s*(.*?)\s*$', re.IGNORECASE)
COMPILER_OTHER_RE = re.compile(r'(?<![\w-])(?:clang(?:\+\+|-cl)?|gcc|g\+\+|cc|c\+\+|cl|msvc|icx|tcc|none)(?![\w+])', re.IGNORECASE)
COMPILER_WHY_RE = re.compile(r'\(\s*[^\s()]+\s+[^\s()]+[^()]*\)')
COMPILER_FORMS = '`Compiler: xcc`, `Compiler: clang 23.1.6 (the tools)` or `Compiler: none (WHY)`'

REQUIRED_SECTIONS = (
    'summary',
    'verification',
    'unverified / skipped',
    'sign-off checklist',
)

FENCE_OPEN_RE = re.compile(r'^\s*(`{3,}|~{3,})(.*)$')
HEADING_H2_RE = re.compile(r'^##\s+(.+?)\s*#*\s*$')
TEMPLATE_ITEM_RE = re.compile(r'^\s*[-*+]\s*\[\s\]\s*\*\*\[([a-z0-9-]+)\]\*\*\s*(.+?)\s*$')
BODY_ITEM_RE = re.compile(r'^\s*[-*+]\s*\[([ xX])\]\s*(?:\*\*)?\[([a-z0-9-]+)\](?:\*\*)?(.*)$')
UNCHECKED_RE = re.compile(r'^\s*[-*+]\s*\[\s\](.*)$')
NA_RE = re.compile(r'\bN\s*/\s*A\b', re.IGNORECASE)
INLINE_CODE_RE = re.compile(r'(`+)([^`\n]+?)\1')
FENCED_BLOCK_RE = re.compile(r'^[ \t]*(`{3,}|~{3,})[^\n]*\n(.*?)^[ \t]*\1[ \t]*$', re.M | re.S)

PLACEHOLDER_WORD_RE = re.compile(r'(?<![A-Za-z0-9_/-])(?:TODO|TBD|FIXME)(?![A-Za-z0-9_/-])')
PLACEHOLDER_ANGLE_RE = re.compile(
    r'<\s*(?:concrete\s+)?(?:reason|command|commands|results?|summary|output|counts?|'
    r'paste\b[^>\n]*|describe\b[^>\n]*|list\b[^>\n]*|explain\b[^>\n]*|fill\b[^>\n]*)\s*>',
    re.IGNORECASE,
)

EVIDENCE_TOKEN_RE = re.compile(
    r'(?:\b(?:cmake|ctest|ninja|python3?|git|sh|bash|llvm-mc|qemu-aarch64|spirv-val)\b'
    r'|tools/[A-Za-z0-9_./-]+'
    r'|\bcheck-[a-z0-9-]+\b'
    r'|\btest[-_][a-z0-9_-]+\b'
    r'|\b\d+\s*/\s*\d+\b'
    r'|\bexit(?:\s+code)?\s+\d+\b'
    r'|\brc\s*=\s*\d+\b)',
    re.IGNORECASE,
)

VACUOUS_VALUES = frozenset({
    '',
    'na',
    'n/a',
    'none',
    'nil',
    'nothing',
    'todo',
    'tbd',
    'fixme',
    'ok',
    'okay',
    'yes',
    'done',
    'pass',
    'passed',
    'tested',
    'works',
    'lgtm',
    'same',
    'skip',
    'skipped',
    'not applicable',
    'does not apply',
    'not needed',
    'see above',
    '...',
})


def normalize_newlines(text):
    return text.replace('\r\n', '\n').replace('\r', '\n')


def normalize_heading(heading):
    text = re.sub(r'\s+', ' ', heading.strip()).lower()
    return re.sub(r'\s*/\s*', ' / ', text)


def _is_fence_open(line):
    m = FENCE_OPEN_RE.match(line)
    if not m:
        return None
    marker, info = m.group(1), m.group(2)
    if marker[0] == '`' and '`' in info:
        return None
    return (marker[0], len(marker))


def _is_fence_close(line, fence):
    ch, length = fence
    stripped = line.strip()
    return len(stripped) >= length and all(c == ch for c in stripped)


def _strip_comments_from_line(line, in_comment):
    """Strip HTML comments from a single line, carrying multi-line comment state."""
    out = []
    pos = 0
    n = len(line)
    while pos < n:
        if in_comment:
            end = line.find('-->', pos)
            if end == -1:
                return ''.join(out), True
            pos = end + 3
            in_comment = False
        else:
            start = line.find('<!--', pos)
            if start == -1:
                out.append(line[pos:])
                return ''.join(out), False
            out.append(line[pos:start])
            pos = start + 4
            in_comment = True
    return ''.join(out), in_comment


def filter_markdown(text, *, keep_fences):
    """Strip HTML comments (outside fences) and optionally strip fenced code blocks."""
    lines = normalize_newlines(text).split('\n')
    out = []
    fence = None
    in_comment = False
    for line in lines:
        if fence is not None:
            if _is_fence_close(line, fence):
                fence = None
            if keep_fences:
                out.append(line)
            continue
        if not in_comment:
            opened = _is_fence_open(line)
            if opened is not None:
                fence = opened
                if keep_fences:
                    out.append(line)
                continue
        cleaned, in_comment = _strip_comments_from_line(line, in_comment)
        out.append(cleaned)
    return '\n'.join(out)


def _strip_inline_code(text):
    return INLINE_CODE_RE.sub('', text)


def split_h2_sections(text):
    """Split Markdown into a dict mapping normalized ## headings to their raw body text."""
    lines = normalize_newlines(text).split('\n')
    sections = {}
    current = None
    buf = []
    fence = None
    in_comment = False
    for line in lines:
        if fence is not None:
            if _is_fence_close(line, fence):
                fence = None
            if current is not None:
                buf.append(line)
            continue
        if not in_comment:
            opened = _is_fence_open(line)
            if opened is not None:
                fence = opened
                if current is not None:
                    buf.append(line)
                continue
        cleaned, next_comment = _strip_comments_from_line(line, in_comment)
        if not in_comment and not next_comment:
            m = HEADING_H2_RE.match(cleaned)
            if m:
                if current is not None:
                    sections[current] = '\n'.join(buf)
                current = normalize_heading(m.group(1))
                buf = []
                in_comment = next_comment
                continue
        in_comment = next_comment
        if current is not None:
            buf.append(line)
    if current is not None:
        sections[current] = '\n'.join(buf)
    return sections


def parse_template_items(template_text):
    """Extract ordered required checklist items [(id, description)] from the PR template."""
    stripped = filter_markdown(template_text, keep_fences=False)
    items = []
    seen = set()
    for line in stripped.split('\n'):
        m = TEMPLATE_ITEM_RE.match(line)
        if not m:
            continue
        item_id, desc = m.group(1), m.group(2)
        if item_id in seen:
            raise ValueError(f'duplicate checklist item id in template: [{item_id}]')
        seen.add(item_id)
        items.append((item_id, desc))
    if not items:
        raise ValueError('no required checklist items (- [ ] **[id]** ...) found in template')
    return items


def _clean_token(text):
    return re.sub(r'^[\s\-*`"\'().,:;]+|[\s\-*`"\'().,:;]+$', '', text).strip().lower()


def _validate_na_reason(item_id, rest):
    """Validate an N/A justification on a signed-off checklist item. Returns error string or None."""
    m = NA_RE.search(rest)
    if not m:
        return None
    if item_id in UNCONDITIONAL_ITEMS:
        return f'[{item_id}]: cannot be marked N/A (this step applies to every PR)'
    after = rest[m.end():]
    if PLACEHOLDER_ANGLE_RE.search(after):
        return f'[{item_id}]: N/A justification still contains a template placeholder'
    reason = re.sub(r'^[\s:\-–—;,()\[\]`"\'*]+', '', after)
    reason = re.sub(r'[\s.,;:\-–—()\[\]`"\'*]+$', '', reason).strip()
    if not reason:
        return f'[{item_id}]: N/A requires a concrete reason (for example "— N/A: <reason>")'
    if reason.lower() in VACUOUS_VALUES or PLACEHOLDER_WORD_RE.fullmatch(reason):
        return f'[{item_id}]: N/A reason {reason!r} is too vague; explain specifically why the step does not apply'
    alnum = sum(ch.isalnum() for ch in reason)
    words = re.findall(r'[A-Za-z0-9]+', reason)
    if alnum < 8 or len(words) < 2:
        return f'[{item_id}]: N/A reason {reason!r} is too short; state a concrete reason (at least 2 words)'
    return None


def _has_concrete_evidence(verification_text):
    """Return True if verification_text contains concrete commands, tool names, or test counts."""
    for m in FENCED_BLOCK_RE.finditer(verification_text):
        block = m.group(2).strip()
        if len(re.sub(r'\s+', '', block)) >= 5:
            return True
    for m in INLINE_CODE_RE.finditer(verification_text):
        code = m.group(2).strip()
        cleaned = _clean_token(code)
        if len(re.sub(r'\s+', '', code)) >= 3 and cleaned not in VACUOUS_VALUES:
            return True
    if EVIDENCE_TOKEN_RE.search(verification_text):
        return True
    return False


def check_pr_body(body_text, template_text):
    """Validate body_text against template_text. Returns a list of human-readable failure messages."""
    required_items = parse_template_items(template_text)
    failures = []

    if body_text is None or not body_text.strip():
        return [
            'PR body is empty; use .github/PULL_REQUEST_TEMPLATE.md and complete all required sections and sign-off items.'
        ]

    normalized = normalize_newlines(body_text)
    sections = split_h2_sections(normalized)

    for heading in REQUIRED_SECTIONS:
        if heading not in sections:
            failures.append(f'missing required section "## {heading.title()}" (match the PR template heading)')

    # 1. Summary section
    if 'summary' in sections:
        summary_visible = filter_markdown(sections['summary'], keep_fences=True).strip()
        summary_prose = _strip_inline_code(filter_markdown(sections['summary'], keep_fences=False))
        compact = re.sub(r'\s+', '', summary_visible)
        if not compact:
            failures.append('section "## Summary" is empty (HTML comments alone do not satisfy it)')
        elif _clean_token(summary_visible) in VACUOUS_VALUES or len(compact) < 10:
            failures.append('section "## Summary" must describe what changed and why')
        elif PLACEHOLDER_ANGLE_RE.search(summary_prose) or PLACEHOLDER_WORD_RE.search(summary_prose):
            failures.append('section "## Summary" still contains template placeholder text')

    # 2. Verification section
    if 'verification' in sections:
        ver_visible = filter_markdown(sections['verification'], keep_fences=True).strip()
        ver_prose = _strip_inline_code(filter_markdown(sections['verification'], keep_fences=False))
        compact = re.sub(r'\s+', '', ver_visible)
        if not compact:
            failures.append('section "## Verification" is empty; paste exact commands run and observed results')
        elif _clean_token(ver_visible) in VACUOUS_VALUES or len(compact) < 20:
            failures.append(
                'section "## Verification" is too brief; list the exact commands run and their results/counts'
            )
        elif PLACEHOLDER_ANGLE_RE.search(ver_prose) or PLACEHOLDER_WORD_RE.search(ver_prose):
            failures.append('section "## Verification" still contains unfilled placeholder text (TODO/TBD/<...>)')
        elif not _has_concrete_evidence(ver_visible):
            failures.append(
                'section "## Verification" lacks concrete command/test evidence (include commands in backticks/code blocks, tool names, or pass/fail counts)'
            )

    # 3. Unverified / Skipped section
    if 'unverified / skipped' in sections:
        unv_visible = filter_markdown(sections['unverified / skipped'], keep_fences=True).strip()
        unv_prose = _strip_inline_code(filter_markdown(sections['unverified / skipped'], keep_fences=False))
        cleaned_unv = _clean_token(unv_visible)
        if not re.sub(r'\s+', '', unv_visible):
            failures.append(
                'section "## Unverified / Skipped" is empty; list skipped/unverified items or explicitly write "None."'
            )
        elif (
            PLACEHOLDER_ANGLE_RE.search(unv_prose)
            or PLACEHOLDER_WORD_RE.search(unv_prose)
            or cleaned_unv in ('todo', 'tbd', 'fixme', '...')
        ):
            failures.append('section "## Unverified / Skipped" still contains unfilled placeholder text')

    # 4. Global unchecked checkboxes outside fenced code blocks and HTML comments
    global_plain = filter_markdown(normalized, keep_fences=False)
    for lineno, line in enumerate(global_plain.split('\n'), 1):
        m = UNCHECKED_RE.match(line)
        if m:
            snippet = m.group(1).strip()
            if len(snippet) > 80:
                snippet = snippet[:77] + '...'
            failures.append(f'unchecked checkbox on line {lineno}: - [ ] {snippet}')

    # 5. Required checklist items inside ## Sign-off checklist
    if 'sign-off checklist' in sections:
        checklist_plain = filter_markdown(sections['sign-off checklist'], keep_fences=False)
        found = {}
        duplicates = set()
        for line in checklist_plain.split('\n'):
            m = BODY_ITEM_RE.match(line)
            if not m:
                continue
            mark, item_id, rest = m.group(1), m.group(2), m.group(3)
            if item_id in found:
                duplicates.add(item_id)
                continue
            found[item_id] = (mark, rest)

        for dup in sorted(duplicates):
            failures.append(f'checklist item [{dup}] appears more than once in "## Sign-off checklist"')

        for item_id, _desc in required_items:
            if item_id not in found:
                failures.append(f'missing required checklist item [{item_id}] in "## Sign-off checklist"')
                continue
            mark, rest = found[item_id]
            if mark.lower() != 'x':
                failures.append(f'required checklist item [{item_id}] is not signed off (- [x])')
                continue
            na_err = _validate_na_reason(item_id, rest)
            if na_err:
                failures.append(na_err)
                continue
            if len(rest.strip()) < 12:
                failures.append(f'required checklist item [{item_id}] is missing its description text')

    return failures


def check_plan_line(body_text, pr_title=None):
    """One warning when the body has not exactly one line for the plan, else None."""
    if pr_title and PLAN_GROUP_RE.search(pr_title):
        return None
    lines = [n for n in filter_markdown(body_text or '', keep_fences=False).split('\n') if PLAN_KIND_RE.match(n)]
    if len(lines) == 1 and PLAN_LINE_RE.match(lines[0]):
        return None
    if not lines:
        what = 'no line says what this pull request is in the plan (#6078)'
    elif len(lines) > 1:
        what = f'{len(lines)} lines say what this pull request is in the plan (#6078), one is right'
    else:
        what = f'the line for the plan (#6078) is not complete: {lines[0].strip()[:80]}'
    return what + ': `Plan: closes #N`, `Plan: part of #N`, `Feature: #N, extends FORM` or `Small: REASON`'


def check_compiler_line(body_text):
    """What is wrong with the line that names the compiler, else None."""
    plain = re.sub(r'[`*]{1,3}(?=\w|:|\s|$)|(?<=\w)[`*]{1,3}', '', filter_markdown(body_text or '', keep_fences=False))
    values = [m.group(1) for m in map(COMPILER_LINE_RE.match, plain.split('\n')) if m]
    if not values:
        return f'no line names the compiler of the kit and of the tools (#6851): {COMPILER_FORMS}'
    for value in values:
        outside = re.sub(r'\([^()]*\)', ' ', value)
        others = COMPILER_OTHER_RE.findall(outside)
        if not others and re.match(r'xcc\b', value, re.IGNORECASE):
            continue
        if not others and not re.search(r'\w', outside):
            what = 'names none'
        elif not COMPILER_WHY_RE.search(value):
            what = 'does not say in parentheses what it compiled, or why it is not xcc'
        elif [o.lower() for o in others] != ['none'] and not re.search(r'\d', outside):
            what = "does not give the compiler's version"
        else:
            continue
        return f'the line for the compiler (#6851) {what}: {value[:80]!r}; write {COMPILER_FORMS}'
    return None


def format_summary(failures, *, pr_number=None, pr_title=None):
    header = '## PR Contract Check'
    if pr_number is not None:
        header += f' (#{pr_number})'
    lines = [header, '']
    if pr_title:
        lines.append(f'**PR:** {pr_title}')
        lines.append('')
    if not failures:
        lines.append('PASS: All required PR contract sections, sign-off items, and verification evidence are present.')
    else:
        lines.append(f'FAIL: {len(failures)} contract violation(s) found:')
        lines.append('')
        for err in failures:
            lines.append(f'- {err}')
        lines.append('')
        lines.append(
            'Fill out `.github/PULL_REQUEST_TEMPLATE.md` completely (check every `- [x]` box, provide concrete commands '
            'and results under `## Verification`, and include a concrete reason for any permitted `N/A`).'
        )
    return '\n'.join(lines) + '\n'


def main(argv=None):
    parser = argparse.ArgumentParser(description='Enforce the xspe PR template sign-off contract.')
    src = parser.add_mutually_exclusive_group(required=True)
    src.add_argument('--body-file', help='Path to a Markdown file containing the PR body ("-" for stdin)')
    src.add_argument('--event-path', help='Path to GitHub Actions pull_request event JSON payload')
    parser.add_argument(
        '--template',
        default=str(DEFAULT_TEMPLATE),
        help='Path to PULL_REQUEST_TEMPLATE.md (default: .github/PULL_REQUEST_TEMPLATE.md)',
    )
    parser.add_argument('--summary-file', default='', help='Optional path to append a Markdown report')
    args = parser.parse_args(argv)

    template_path = Path(args.template)
    if not template_path.is_file():
        print(f'check-pr-contract: template not found: {template_path}', file=sys.stderr)
        return 2
    template_text = template_path.read_text(encoding='utf-8')

    pr_number = None
    pr_title = None
    opened = None  # a body from a file is one to be opened
    if args.event_path:
        event_path = Path(args.event_path)
        if not event_path.is_file():
            print(f'check-pr-contract: event payload not found: {event_path}', file=sys.stderr)
            return 2
        event = json.loads(event_path.read_text(encoding='utf-8'))
        pr = event.get('pull_request')
        if not isinstance(pr, dict):
            print('check-pr-contract: event JSON has no "pull_request" object', file=sys.stderr)
            return 2
        body_text = pr.get('body') or ''
        pr_number = pr.get('number')
        pr_title = pr.get('title')
        opened = pr.get('created_at')
    else:
        if args.body_file == '-':
            body_text = sys.stdin.read()
        else:
            body_path = Path(args.body_file)
            if not body_path.is_file():
                print(f'check-pr-contract: body file not found: {body_path}', file=sys.stderr)
                return 2
            body_text = body_path.read_text(encoding='utf-8')

    try:
        failures = check_pr_body(body_text, template_text)
    except ValueError as exc:
        print(f'check-pr-contract: invalid template: {exc}', file=sys.stderr)
        return 2

    warnings = [('Plan line', check_plan_line(body_text, pr_title))]
    compiler = check_compiler_line(body_text)
    if compiler and opened and opened < COMPILER_LINE_SINCE:
        warnings.append(('Compiler line', f'{compiler} (asked of those opened since {COMPILER_LINE_SINCE})'))
    elif compiler:
        failures.append(compiler)

    report = format_summary(failures, pr_number=pr_number, pr_title=pr_title)
    for title, warning in warnings:
        if warning:
            report += f'\nWARNING, not a failure: {warning}.\n'
            print((f'::warning title={title}::' if args.event_path else 'WARNING: ') + warning)
    if args.summary_file:
        with open(args.summary_file, 'a', encoding='utf-8') as fh:
            fh.write(report)

    if failures:
        for err in failures:
            print(f'FAIL: {err}')
        print(f'check-pr-contract: {len(failures)} violation(s)')
        return 1

    print('OK: PR contract satisfied')
    return 0


if __name__ == '__main__':
    sys.exit(main())
