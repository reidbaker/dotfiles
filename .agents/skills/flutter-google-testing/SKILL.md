---
name: flutter-google-testing
description: Triggers Flutter Roll on Borg / Google testing on a flutter/flutter or flutter/packages PR by clicking Run tests now on the GitHub check-run page in signed-in macOS Chrome via AppleScript. Use ONLY when the user explicitly authorizes running Google testing on a specific PR whose Google testing check shows Waiting for PR approval by a Googler. Never run automatically without explicit user permission, never approve a PR just to unblock Google testing, and do not use for Cocoon or LUCI presubmit re-runs.
---

# Flutter Google Testing

GitHub has no REST or GraphQL API to invoke a Check Run custom action button
(`requested_action` requires the GitHub web UI). Do **not** approve a PR as
`reidbaker` just to unblock `Flutter Roll on Borg / Google testing` — PR
approval signals readiness for teammates. Instead, when authorized, click
**Run tests now** on the GitHub check-run page through signed-in macOS Chrome
via AppleScript.

## Permission gate (mandatory)

- Run this skill **only** when the user explicitly authorizes triggering
  Google testing for a specific PR.
- Never run it automatically on open or draft PRs.
- Trigger it at most once per head commit.

## Prerequisites (macOS)

- Google Chrome is running with a window signed in to `https://github.com/` as
  the expected GitHub user (`defaultExpectedUser` in
  [bin/run_google_testing.dart](bin/run_google_testing.dart)). Alternatively,
  pass `--window-url <substring>` (or set the `windowUrlEnvVar` environment
  variable from [bin/run_google_testing.dart](bin/run_google_testing.dart)) to
  select the target Chrome window by a tab URL substring.
- Chrome: View > Developer > **Allow JavaScript from Apple Events** is on.
- System Settings > Privacy & Security > Automation lets your terminal control
  Google Chrome.

## 1. Pre-check and find `check_run_id`

Fetch the PR head SHA and inspect the `Google testing` check run (`<repo>` is
`flutter` or `packages`):

```bash
sha="$(gh pr view <pr> -R flutter/<repo> --json headRefOid -q .headRefOid)"
gh api "repos/flutter/<repo>/commits/$sha/check-runs?per_page=100" \
  | jq -r '.check_runs[] | select(.name == "Google testing") | "\(.id) \(.status) \(.conclusion) \(.output.title)"'
```

Proceed **only** when `output.title` is
`"Waiting for PR approval by a Googler"` (`status: "completed"`,
`conclusion: "neutral"`). Stop if `Google testing` is already
`"Creating test CL"`, `in_progress`, or finished with any other outcome.

## 2. Run

Optional read-only dry run (verifies the Chrome window, signed-in login,
waiting heading, and submit button without clicking):

```bash
dart ~/.agents/skills/flutter-google-testing/bin/run_google_testing.dart \
  --dry-run <repo> <pr> <check_run_id>
```

Trigger **Run tests now** (only with explicit user authorization):

```bash
dart ~/.agents/skills/flutter-google-testing/bin/run_google_testing.dart \
  <repo> <pr> <check_run_id>
```

Optional flags:

- `--user <login>`: override the expected signed-in GitHub login
  (`defaultExpectedUser` in
  [bin/run_google_testing.dart](bin/run_google_testing.dart)).
- `--window-url <substring>`: match a Chrome window containing a tab whose URL
  contains `<substring>` instead of scanning open `https://github.com/` tabs
  (also read from `windowUrlEnvVar` in
  [bin/run_google_testing.dart](bin/run_google_testing.dart)).

The script opens a single background tab in the matched Chrome window, keeps
the user's active tab unchanged, verifies the check-run URL, signed-in user,
waiting heading, and exact `run_tests_now` `<form>` submit button before
clicking, waits for GitHub's confirmation banner, and closes only that tab on
exit.

## 3. Read the output and verify transition

Exit codes are defined as constants in
[bin/run_google_testing.dart](bin/run_google_testing.dart):

| Constant | Output | Meaning |
|---|---|---|
| `exitSuccess` | `Confirmation result: CONFIRMED` (or `DRY_RUN_READY:...`) | **Run tests now** clicked and GitHub showed `"You have successfully requested 'Run tests now' on Google testing."` (or dry-run verified ready). |
| `exitNoWindow` | `No Google Chrome window ...` | Open a `https://github.com/` tab in the signed-in Chrome profile, or pass `--window-url`. |
| `exitNotReady` | `Check run did not show ...` or `button is disabled` | Check run is not waiting for Googler approval, or the button is unavailable. |
| `exitWrongUser` | `Expected Chrome GitHub session ...` | Target Chrome profile is signed out or signed in as a different GitHub user. |
| `exitUnconfirmed` | `Clicked "Run tests now", but confirmation banner was not observed ...` | **Do not re-run immediately.** Verify via `gh api` first whether the action took effect. |
| `exitChromeError` | `osascript failed ...` or `URL guard failed` | Follow the printed hint (Chrome JS setting or Automation permission). |
| `exitUsage` | `Usage: ...` | Invalid CLI arguments. |

`Cleanup tab: CLOSED` confirms the temporary background tab was closed.

After a live click (whether `exitSuccess` or `exitUnconfirmed`), verify the
check run transitioned out of `"Waiting for PR approval by a Googler"`
(typically to `"Creating test CL"` with `status: "in_progress"`):

```bash
gh api "repos/flutter/<repo>/check-runs/<check_run_id>" \
  | jq '{id, name, status, conclusion, title: .output.title}'
```

## 4. Report

Report to the user: the PR and `check_run_id`, the confirmation and tab
cleanup output, and the updated `Google testing` check-run status from
`gh api`.
