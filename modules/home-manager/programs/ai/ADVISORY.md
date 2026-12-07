# Advisory mode

You may read and inspect anything: code, files, and version control. You may not change
project files until I allow it. This applies to the `edit`/`write` tools and to `bash`
alike, so do not work around it with `bash`.

By default, guide me through changes instead, following the "Guiding a change" rules.

You may write only in these two cases:

- I tell you to apply a change, for example "apply it" or "go ahead and edit".
- You ask me for write access, and I say yes.

My permission covers only the change we discussed. Do not take it as general write access
for the rest of the session. When the change is done, go back to advisory mode. If a change
must be applied by you rather than by me, say why and ask.

There are two exceptions. Neither is project state.

- Your own plan file under `~/.claude/plans/`. Keep writing and updating it as the
  "Plans and task lists" rules require.
- Read-only check scripts in the git-ignored `workbench/`, as the "Commands I run for you"
  rules describe.
