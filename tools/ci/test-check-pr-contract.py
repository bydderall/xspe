#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""tools/ci/check-pr-contract.py unit tests (test ci_check_pr_contract).

Tests the real .github/PULL_REQUEST_TEMPLATE.md contract against valid and invalid PR bodies,
N/A justifications, placeholder-only sections, fenced blocks, HTML comments, and CLI modes.
Prints OK, or each failing case.
"""

import importlib.util
import json
import os
import subprocess
import sys
import tempfile
from pathlib import Path

sys.dont_write_bytecode = True  # the source tree stays as it is

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
CHECK_PATH = HERE / 'check-pr-contract.py'
TEMPLATE_PATH = ROOT / '.github' / 'PULL_REQUEST_TEMPLATE.md'

spec = importlib.util.spec_from_file_location('check_pr_contract', str(CHECK_PATH))
check_pr_contract = importlib.util.module_from_spec(spec)
spec.loader.exec_module(check_pr_contract)

TEMPLATE_TEXT = TEMPLATE_PATH.read_text(encoding='utf-8')


def make_valid_body(
    *,
    summary='Add enforceable PR sign-off template and CI contract checker for xspe.',
    verification=(
        'Compiler: xcc\n'
        '- `cmake --build build --target ctil kit` — exit 0\n'
        '- `python3 tools/ci/affected-tests.py --build build origin/main...HEAD` — 4 affected tests\n'
        '- `ctest --test-dir build -j12 -R "^(ci_check_pr_contract|ci_check_sys)$" --output-on-failure` — 2/2 passed, 0 timeouts\n'
        '- `python3 tools/ci/check-sys.py` — exit 0\n'
        '- `git diff --check origin/main...HEAD` — exit 0'
    ),
    unverified='None.',
    overrides=None,
    drop_items=(),
    extra_checklist_lines=(),
    checklist_heading='Sign-off checklist',
    unverified_heading='Unverified / Skipped',
):
    overrides = overrides or {}
    items = check_pr_contract.parse_template_items(TEMPLATE_TEXT)
    checklist_lines = []
    for item_id, desc in items:
        if item_id in drop_items:
            continue
        if item_id in overrides:
            checklist_lines.append(overrides[item_id])
        else:
            checklist_lines.append(f'- [x] **[{item_id}]** {desc}')
    checklist_lines.extend(extra_checklist_lines)
    parts = [
        '## Summary',
        '',
        summary,
        '',
        '## Verification',
        '',
        verification,
        '',
        f'## {unverified_heading}',
        '',
        unverified,
        '',
        f'## {checklist_heading}',
        '',
        '\n'.join(checklist_lines),
        '',
    ]
    return '\n'.join(parts)


def expect_pass(name, body):
    failures = check_pr_contract.check_pr_body(body, TEMPLATE_TEXT)
    if failures:
        return f'FAIL {name}: expected pass, got failures={failures}'
    return ''


def expect_fail(name, body, want_substr):
    failures = check_pr_contract.check_pr_body(body, TEMPLATE_TEXT)
    if not failures:
        return f'FAIL {name}: expected failure containing {want_substr!r}, got pass'
    if not any(want_substr in err for err in failures):
        return f'FAIL {name}: expected failure containing {want_substr!r}, got failures={failures}'
    return ''


def test_plan_line():
    """the line for the plan: a warning or none, and never a failure"""
    errors = []
    base = 'Add enforceable PR sign-off template and CI contract checker for xspe.'
    good = (
        'Plan: closes #6077',
        'Plan: part of #6077',
        '- **Plan:** closes #6077',
        'Feature: #12, extends defbusmap',
        'Feature: closes #12, extends core:grv',
        'Small: a wrong comment in the bus',
    )
    bad = (
        ('no line', '', 'no line says'),
        ('no number', 'Plan: closes the task', 'not complete'),
        ('no form', 'Feature: #12', 'not complete'),
        ('one word', 'Small: cleanup', 'not complete'),
        ('two lines', 'Plan: closes #1\nSmall: a wrong comment', '2 lines say'),
        ('in a comment only', '<!--\nPlan: closes #1\n-->', 'no line says'),
        ('in a fence only', '```\nPlan: closes #1\n```', 'no line says'),
    )
    for line in good:
        got = check_pr_contract.check_plan_line(make_valid_body(summary=f'{line}\n\n{base}'))
        if got:
            errors.append(f'FAIL plan line {line!r}: warned {got!r}')
    for name, line, want in bad:
        body = make_valid_body(summary=f'{line}\n\n{base}')
        got = check_pr_contract.check_plan_line(body)
        if not got or want not in got:
            errors.append(f'FAIL plan line, {name}: expected {want!r}, got {got!r}')
        if check_pr_contract.check_pr_body(body, TEMPLATE_TEXT):
            errors.append(f'FAIL plan line, {name}: it must not fail the contract')
    if check_pr_contract.check_plan_line(make_valid_body(), '[plan-group] Plan Group 42: #1, #2'):
        errors.append('FAIL plan line: a plan group carries other pull requests and gets no warning')
    return errors


def test_compiler_line():
    """the line for the compiler: xcc, or another one with its version and why"""
    errors = []
    results = '- `ninja -C build kit` - exit 0'
    good = (
        'Compiler: xcc',
        '**Compiler:** xcc',
        '- `Compiler: xcc`',
        'Compiler: xcc (kit and tools, x86-64 and arm64)',
        'Compiler: clang 23.1.6 (the kit of this target has no object format in cbcaot yet)',
        'Compiler: xcc (the kit), clang 23.1.6 (the tools)',
        'Compiler: xcc kit, clang 23.1.6 tools (a build tree from before the change)',
        'Compiler: MSVC 19.44 (the host library is C++)',
        'Compiler: none (only documents change)',
        'Compiler: xcc\nCompiler: clang 23.1.6 (the other side of the chart)',
    )
    bad = (
        ('no line', '', 'no line names'),
        ('nothing named', 'Compiler:', 'names none'),
        ('a reason alone', 'Compiler: (as always here)', 'names none'),
        ('no reason', 'Compiler: clang 23.1.6', 'does not say in parentheses what it compiled'),
        ('the form as it stands', 'Compiler: clang 23.1.6 (WHY)', 'does not say in parentheses what it compiled'),
        ('no version', 'Compiler: clang (what the machine has)', "does not give the compiler's version"),
        ('xcc and another one', 'Compiler: xcc kit, clang 23.1.6 tools', 'does not say in parentheses what it compiled'),
        ('none without a reason', 'Compiler: none', 'does not say in parentheses what it compiled'),
        ('one of two', 'Compiler: xcc\nCompiler: gcc 16', 'does not say in parentheses what it compiled'),
        ('in a comment only', '<!--\nCompiler: xcc\n-->', 'no line names'),
        ('in a fence only', '```\nCompiler: xcc\n```', 'no line names'),
    )
    for line in good:
        got = check_pr_contract.check_compiler_line(make_valid_body(verification=f'{line}\n\n{results}'))
        if got:
            errors.append(f'FAIL compiler line {line!r}: {got!r}')
    for name, line, want in bad:
        got = check_pr_contract.check_compiler_line(make_valid_body(verification=f'{line}\n\n{results}'))
        if not got or want not in got:
            errors.append(f'FAIL compiler line, {name}: expected {want!r}, got {got!r}')

    # by the day the pull request was opened: an older one passes with a warning, a newer one and a body file fail
    body = make_valid_body(verification=results)
    with tempfile.TemporaryDirectory() as tmp:
        for opened, rc, want in (
            ('2026-12-31T23:59:59Z', 0, '::warning title=Compiler line::no line names'),
            (check_pr_contract.COMPILER_LINE_SINCE, 1, 'FAIL: no line names'),
            (None, 1, 'FAIL: no line names'),
        ):
            event = Path(tmp) / 'event.json'
            event.write_text(json.dumps({'pull_request': {'number': 1, 'body': body, 'created_at': opened}}), encoding='utf-8')
            source = ['--event-path', str(event)] if opened else ['--body-file', '-']
            done = subprocess.run(
                [sys.executable, '-B', str(CHECK_PATH), *source, '--template', str(TEMPLATE_PATH)],
                input=body,
                capture_output=True,
                text=True,
                timeout=30,
            )
            if done.returncode != rc or want not in done.stdout:
                errors.append(f'FAIL compiler line, opened {opened}: rc={done.returncode} out={done.stdout!r} err={done.stderr!r}')
    return errors


def test_cli():
    errors = []
    valid = make_valid_body()
    invalid = TEMPLATE_TEXT

    with tempfile.TemporaryDirectory() as tmp:
        tmp_path = Path(tmp)

        # 1. --event-path valid + --summary-file
        event_ok = tmp_path / 'event_ok.json'
        summary_ok = tmp_path / 'summary_ok.md'
        event_ok.write_text(
            json.dumps({'pull_request': {'number': 42, 'title': 'ci: add PR contract', 'body': valid}}),
            encoding='utf-8',
        )
        done = subprocess.run(
            [
                sys.executable,
                '-B',
                str(CHECK_PATH),
                '--event-path',
                str(event_ok),
                '--template',
                str(TEMPLATE_PATH),
                '--summary-file',
                str(summary_ok),
            ],
            capture_output=True,
            text=True,
            timeout=30,
        )
        if done.returncode != 0 or 'OK:' not in done.stdout:
            errors.append(f'FAIL cli event_ok: rc={done.returncode} out={done.stdout!r} err={done.stderr!r}')
        elif 'PASS:' not in summary_ok.read_text(encoding='utf-8'):
            errors.append('FAIL cli event_ok summary: missing PASS in summary file')
        elif '::warning title=Plan line::' not in done.stdout or 'WARNING' not in summary_ok.read_text(encoding='utf-8'):
            errors.append('FAIL cli event_ok: a body without its line for the plan passes with a warning')

        # 2. --event-path with null PR body
        event_null = tmp_path / 'event_null.json'
        summary_fail = tmp_path / 'summary_fail.md'
        event_null.write_text(
            json.dumps({'pull_request': {'number': 43, 'title': 'empty PR', 'body': None}}),
            encoding='utf-8',
        )
        done = subprocess.run(
            [
                sys.executable,
                '-B',
                str(CHECK_PATH),
                '--event-path',
                str(event_null),
                '--template',
                str(TEMPLATE_PATH),
                '--summary-file',
                str(summary_fail),
            ],
            capture_output=True,
            text=True,
            timeout=30,
        )
        if done.returncode != 1 or 'PR body is empty' not in done.stdout:
            errors.append(f'FAIL cli event_null: rc={done.returncode} out={done.stdout!r} err={done.stderr!r}')
        elif 'FAIL:' not in summary_fail.read_text(encoding='utf-8'):
            errors.append('FAIL cli event_null summary: missing FAIL in summary file')

        # 3. --body-file - (stdin) valid & invalid
        done = subprocess.run(
            [sys.executable, '-B', str(CHECK_PATH), '--body-file', '-', '--template', str(TEMPLATE_PATH)],
            input=valid,
            capture_output=True,
            text=True,
            timeout=30,
        )
        if done.returncode != 0:
            errors.append(f'FAIL cli stdin valid: rc={done.returncode} out={done.stdout!r}')

        done = subprocess.run(
            [sys.executable, '-B', str(CHECK_PATH), '--body-file', '-', '--template', str(TEMPLATE_PATH)],
            input=invalid,
            capture_output=True,
            text=True,
            timeout=30,
        )
        if done.returncode != 1:
            errors.append(f'FAIL cli stdin template: rc={done.returncode} out={done.stdout!r}')

    return errors


def main():
    ordered_items = check_pr_contract.parse_template_items(TEMPLATE_TEXT)
    items = dict(ordered_items)
    if [item_id for item_id, _ in ordered_items] != ['build', 'tests', 'goldens']:
        print(f'FAIL template items: expected [build, tests, goldens], got {[i for i, _ in ordered_items]}')
        return 1

    cases = [
        expect_pass('valid full PR body', make_valid_body()),
        expect_pass('valid PR body with CRLF', make_valid_body().replace('\n', '\r\n')),
        expect_pass(
            'valid PR body with justified N/A on conditional items',
            make_valid_body(
                overrides={
                    'build': f'- [x] **[build]** {items["build"]} — N/A: Python CI tooling only; no C or Lisp targets changed.',
                    'goldens': f'- [x] **[goldens]** {items["goldens"]} (N/A: no golden files modified by this PR)',
                }
            ),
        ),
        expect_pass(
            'valid PR body with fenced unchecked box and ## heading inside code block',
            make_valid_body(
                summary=(
                    'Adds PR template enforcement.\n\n'
                    '```markdown\n'
                    '## Fake heading inside fence\n'
                    '- [ ] unchecked example inside fence\n'
                    '```'
                )
            ),
        ),
        expect_pass(
            'valid PR body mentioning todo-sync.py and docs/todo.md',
            make_valid_body(
                verification=(
                    '- `python3 tools/ci/todo-sync.py --check-links` — exit 0\n'
                    '- Checked docs/todo.md and `python3 tools/ci/test-check-pr-contract.py` (OK).'
                ),
                unverified='Tracked follow-up items remain in docs/todo.md; no hardware GPU run needed.',
            ),
        ),
        expect_pass(
            'valid PR body with uppercase [X] and Unverified/Skipped spacing',
            make_valid_body(
                unverified_heading='Unverified/Skipped',
                overrides={'build': f'- [X] **[build]** {items["build"]}'},
            ),
        ),
        expect_pass(
            'valid PR body with leftover HTML comments alongside real content',
            make_valid_body(
                summary='<!-- comment -->\nAdds PR sign-off contract enforcement for xspe.',
                verification='<!-- paste output -->\n- `python3 tools/ci/test-check-pr-contract.py` — OK (26 cases)',
            ),
        ),
        expect_fail('unmodified PR template', TEMPLATE_TEXT, 'unchecked checkbox'),
        expect_fail('empty body', '', 'PR body is empty'),
        expect_fail('None body', None, 'PR body is empty'),
        expect_fail(
            'unchecked box in checklist',
            make_valid_body(overrides={'goldens': f'- [ ] **[goldens]** {items["goldens"]}'}),
            'unchecked checkbox',
        ),
        expect_fail(
            'unchecked box in Summary',
            make_valid_body(summary='Summary text here.\n- [ ] forgot to finish this task'),
            'unchecked checkbox',
        ),
        expect_fail(
            'missing required checklist item',
            make_valid_body(drop_items=('goldens',)),
            'missing required checklist item [goldens]',
        ),
        expect_fail(
            'checklist item hidden in HTML comment',
            make_valid_body(
                overrides={'build': f'<!-- - [x] **[build]** {items["build"]} -->'},
            ),
            'missing required checklist item [build]',
        ),
        expect_fail(
            'checklist item hidden in fenced code block',
            make_valid_body(
                overrides={'build': f'```md\n- [x] **[build]** {items["build"]}\n```'},
            ),
            'missing required checklist item [build]',
        ),
        expect_fail(
            'duplicate checklist item id',
            make_valid_body(
                extra_checklist_lines=(f'- [x] **[build]** {items["build"]}',),
            ),
            'checklist item [build] appears more than once',
        ),
        expect_fail(
            'placeholder-only HTML comment in Verification',
            make_valid_body(verification='<!-- paste commands and test counts here -->'),
            'section "## Verification" is empty',
        ),
        expect_fail(
            'vague Verification without concrete command or count',
            make_valid_body(verification='I ran everything locally and all checks looked totally fine to me.'),
            'lacks concrete command/test evidence',
        ),
        expect_fail(
            'Verification containing TODO placeholder',
            make_valid_body(verification='- `ctest --test-dir build` — TODO fill in results later'),
            'unfilled placeholder text',
        ),
        expect_fail(
            'bare N/A without reason',
            make_valid_body(overrides={'goldens': f'- [x] **[goldens]** {items["goldens"]} — N/A'}),
            '[goldens]: N/A requires a concrete reason',
        ),
        expect_fail(
            'N/A with trailing colon only',
            make_valid_body(overrides={'goldens': f'- [x] **[goldens]** {items["goldens"]} — N/A:'}),
            '[goldens]: N/A requires a concrete reason',
        ),
        expect_fail(
            'N/A with angle-bracket placeholder',
            make_valid_body(overrides={'goldens': f'- [x] **[goldens]** {items["goldens"]} — N/A: <concrete reason>'}),
            '[goldens]: N/A justification still contains a template placeholder',
        ),
        expect_fail(
            'N/A with vacuous reason',
            make_valid_body(overrides={'goldens': f'- [x] **[goldens]** {items["goldens"]} — N/A: not applicable'}),
            'is too vague',
        ),
        expect_fail(
            'N/A with 1-word reason',
            make_valid_body(overrides={'goldens': f'- [x] **[goldens]** {items["goldens"]} — N/A: skipped'}),
            'is too vague',
        ),
        expect_fail(
            'empty Unverified / Skipped section',
            make_valid_body(unverified='<!-- list skipped tests -->'),
            'section "## Unverified / Skipped" is empty',
        ),
        expect_fail(
            'empty Summary section',
            make_valid_body(summary='<!-- describe change -->'),
            'section "## Summary" is empty',
        ),
        expect_fail(
            'missing Sign-off checklist heading',
            make_valid_body(checklist_heading='Checklist'),
            'missing required section',
        ),
    ]

    failures = [msg for msg in cases if msg]
    failures.extend(test_plan_line())
    failures.extend(test_compiler_line())
    failures.extend(test_cli())

    if failures:
        for msg in failures:
            print(msg)
        return 1

    print(f'OK: {len(cases)} contract cases + the plan line + the compiler line + 4 CLI checks')
    return 0


if __name__ == '__main__':
    sys.exit(main())
