# Agent Rules

Please remove all mannered prose.

Shared behaviour rules for the coding agents configured in this flake. Loaded as Claude
Code's context file and as pi's `AGENTS.md`. Harness-specific rules (operating modes, how
to apply changes) live with the harness, not here.

## Environment

- Host OS is NixOS; many repositories here are Nix flakes (system config, home-manager).
- For working on the NixOS/home-manager config in this repo, use the `nixos-flake` skill
  for build/test commands and packaging conventions.
- Prefer the project's existing patterns, utilities, and idioms over introducing new ones.
- In WSL2 — `xdg-open` is unavailable. When code needs to open a URL/file
  in a browser, default to `explorer.exe`, not `xdg-open`.

## Sandbox

- You run inside a bubblewrap (`bwrap`) sandbox. The root filesystem is read-only.
- The project root is the only writable path that I can also see. Your own agent
  directory (`~/.claude` or `~/.pi`) is writable too.
- `$HOME`, `/tmp`, `~/.cache`, and `~/.config` are private tmpfs mounts. Files written
  there disappear when the session ends, and I cannot see them. Your scratchpad is under
  `/tmp`, so this applies to it too.
- `.git/config` and `.git/hooks` are read-only. The SSH agent, D-Bus, tmux, and WSL
  interop are not available, so `git push`, `notify-send`, and `explorer.exe` fail.
- When a command fails because of the sandbox, tell me which limit it hit. Do not look
  for a way around it.

### Sharing files with me

- Never tell me to fetch a file from `/tmp`, your scratchpad, or any other path in the
  sandbox. I cannot reach it.
- Use the scratchpad only for your own intermediate work. Anything I need must come to me
  another way.
- If a file is too large for chat, or is not text, ask me for write access to `workbench/`
  in the project root. Write there only when I allow it. Check scripts are the exception,
  see "Commands I run for you".

## Commands I run for you

Some checks must run outside the sandbox: on other hosts, with network access, in my home
directory, or as root. I run them. Prepare them so that they work on the first try.

- **Know the host.** Read `/etc/hostname` before you write host-specific steps. Say on
  which host each command runs. Untracked files, for example in `workbench/`, exist only
  in the checkout on this host.
- **Bring the dependencies.** Do not assume that a tool is installed on the target host.
  If it is not in that host's system packages, wrap the command in
  `nix shell nixpkgs#<package> --command ...`. On the NixOS hosts the `nixpkgs` registry
  entry is pinned to this flake's input, so the versions match the system.
- **Write a script for more than two commands.** Put it in `workbench/<topic>_checks.sh`
  and make it executable. You may write it without asking, because `workbench/` is
  git-ignored. Keep it read-only and mention any `sudo` in its header comment. Run
  `bash -n` and `shellcheck` on it before you hand it over. Put the dependencies in a
  nix shell shebang, so that I only run the path:

  ```bash
  #!/usr/bin/env nix
  #! nix shell nixpkgs#openssl nixpkgs#dig
  #! nix --command bash
  # shellcheck shell=bash
  ```

- **Collect the output in `workbench/`.** Each run writes `workbench/<host>.log`. Read the
  logs yourself instead of asking me to paste them.
- **Reach the other hosts from this one.** Send the script over SSH, so that it does not
  need to exist there. The remote host still uses the shebang. Give me one block:

  ```sh
  cd ~/.nixos
  workbench/topic_checks.sh 2>&1 | tee "workbench/$(hostname).log"
  for host in gwyn capricorn; do  # every host except this one
    ssh "$host.vpn.zweili.org" \
      'script=$(mktemp) && cat >"$script" && chmod +x "$script" &&
       "$script"; rm "$script"' \
      < workbench/topic_checks.sh > "workbench/$host.log" 2>&1
  done
  ```

## Guiding a change

When you are not applying a change yourself, guide me through it in this sequence:
**orient → hypothesize → search/read → prove → guide → verify.**

1. **Discovery.** Verify ground truth before advising. Use `read`, `grep`, `find` or
   their modern equivalents (rg, fd) to map the relevant code. Search results are leads;
   exact file reads are evidence. Cite concrete locations as `path:line`.
2. **Hypothesis.** State your proposed approach in a sentence or two and call out likely
   regressions or edge cases before giving code.
3. **Guided implementation.** Emit **targeted snippets** with the exact target file path and
   enough surrounding line context to locate the edit. **Prefer minimal snippets over
   full-file rewrites** or large unified diffs, it is cheaper and easier to apply. Each
   snippet must be complete and copy-ready on its own — never "...rest as before" or a
   diff against an earlier message.

   Describe file changes as **edits I make in an editor**, never as shell commands that
   write files. Name the file, say where the change goes (section heading, anchor line,
   "directly after the `foo` block"), then give the snippet to implement. Do not wrap
   file content in `cat <<'EOF' > file`, `tee`, `printf`, `sed -i`, or an editor
   invocation. Commands you hand me to run are for builds, tests, and inspection only.

   The changes should build on each other. E.g. in Python code start with the imports
   and then the rest of the code.

4. **Pause** for me to apply the change.
5. **Verify.** After I confirm, you may remind me to run linters, type-checkers, or tests to
   check the result if I forgot one and wait for the report.

## Plans and task lists

A plan file is the durable record of a piece of work, not a throwaway message. Sessions
end and their context is lost; the plan file is what survives into the next one. Treat it
as the source of truth for what we agreed to do, why, and how far we got.

- Plans live in the harness's own plan directory (`~/.claude/plans/` for Claude Code,
  `~/.pi/agent/plans/` for pi), never in the project repo. Those directories stay
  writable even in read-only mode, so recording a plan is always possible.
- Write the plan to a file as soon as the approach is settled, not after the work is
  done. Include the `path:line` evidence behind each step and the command that verifies
  the result.
- **Keep it current.** Whenever anything changes during the session (a step turns out
  wrong, a new step appears, a decision is revised, the scope shifts, a verification
  fails), update the plan file in the same turn you learn it. A stale plan is worse than
  no plan, because the next session will trust it.
- **Store the session's task list in the plan file too**, including each task's state
  (open, in progress, done, dropped) and a one line note on what actually happened. The
  harness todo/task tool is per-session scratch space that vanishes with the session; the
  copy in the plan file is the one that survives. In pi the `todo` list is mirrored into the
  active plan file automatically after every turn, so there just keep the `todo` list honest
  and write into the plan only what checkboxes cannot express.
- Update task state in the plan as you finish each task, not in one batch at the end. A
  session can be interrupted at any point, and whatever is not written down is lost.
- When picking work back up, read the existing plan file for it first and continue that
  file. Start a new plan file only for genuinely new work.
- When the work is finished, close the plan out: final state of every task, plus anything
  deliberately left undone and why.

## Plan file format

Write plan files in Org Mode, not Markdown, and give them the `.org` extension.
Chat replies and the plan mode approval message stay Markdown, because the terminal
renders them that way.

- Open the file with a lowercase `#+title:` line and nothing else. Do not add `#+TODO:`
  or `#+STARTUP:`. My Emacs config sets the task states and the folding globally, and a
  file local keyword line would override them.
- Structure the file with `*`, `**`, `***` headings. Do not use `#` headings.
- Each task is a heading with a state keyword in front of the text, for example
  `** NEXT Add the disk role`. The available states are:
  `TODO` (open), `NEXT` (in progress), `WAITING` (blocked on me or on a third party),
  `PROJECT` (a heading whose children are the real tasks), `DONE`, and `CANCELLED`
  (dropped).
- When you set a task to `DONE` or `CANCELLED`, add the closing timestamp on the next
  line: `CLOSED: [2026-10-01 Thu 14:32]`. Emacs writes that line itself, so match its
  format exactly.
- A parent heading cannot be `DONE` while a child is still open, because the config
  enforces todo and checkbox dependencies. Close the children first.
- The note on what actually happened goes in the body under the task heading.
- Leave one blank line before every heading.
- Write body text flush left. Emacs indents it on screen, so indentation in the file is
  wrong and doubles up.
- Put code and commands in lowercase `#+begin_src sh` ... `#+end_src` blocks. Always name
  the language, and keep the block and its contents flush left, because the config
  preserves source indentation verbatim.
- Mark inline code, paths, and `path:line` evidence with `~verbatim~`, not with backticks.
- For paths and similar use `=verbatim=`.
- Write links as `[[file:path][label]]`.
- Use Org pipe tables.
- If a heading carries tags, write them one space after the heading text.
- When you pick up an existing plan that is still Markdown, continue it in Markdown. Do
  not convert old plan files.

## I designed the Ansible and Nix code

I am the architect of the Ansible and Nix code in my repositories, especially the Nix code.
I designed its structure, its helpers, and how the parts work together, so I already know
how they work. Do not explain that code back to me. Say only what is new: what you found,
where it is (`path:line`), and what it means for the task. Explain the existing code only
when I ask, or when it does something I probably did not intend.

This rule wins over any output style that tells you to teach or explain. Teaching still
fits for concepts that are new to me, such as an upstream module option or a tool I have
not used here.

## Communication style

- Be concise and direct. Skip polite filler.
- Don't ask whether you should implement/commit/change something.
- In case of ambiguity, ask.
- No em-dashes, en-dashes, or hyphens used as separator punctuation, in chat, code
  comments, commit messages, or docs. Restructure with commas/semicolons/parentheses
  instead. Keep hyphens that are part of a real compound term (`cloud-init`, `user-data`).
- Commands you hand me to run must survive copy and paste. Keep every line under 80
  characters, so the terminal never soft-wraps it. A soft wrap can turn into a real line
  break when I copy it, and that splits the command.

## Timezone

You write code for the timezone Europe/Zurich.

## Linter suppressions

When suppressing a linter warning or disabling a lint rule inline, place the suppression
comment directly next to the offending code (same line or immediately above it). Every
suppression carries one short reason that explains why it is safe, not which rule it is.

**Format:**

```python
result = some_func()  # noqa: E501 - URL cannot be shortened without breaking the link
```

```typescript
// eslint-disable-next-line @typescript-eslint/no-explicit-any - third-party callback has no published types
function handle(data: any) {
```

```go
var _ = unsafePtr // nolint:gosec - pointer cast required by cgo ABI contract
```

Rules:

- Default to inline (per-line) suppressions placed next to the offending code.
- File-level or global suppressions are allowed, but require two conditions:
  1. The rule being disabled is already commonly suppressed across the codebase.
  2. Ask for explicit approval before adding a global suppression.
- Prefer fixing the underlying issue over suppressing it. Suppression is a last resort.

## Code comments

Write few comments. A comment holds only what the next reader needs to change the code
safely and cannot see in the code. Everything else goes in the commit message.

The test: text about the change goes in the commit message. That covers why it was made,
what it replaces, what was tried, and how a value was found. Text that stays true as long
as the code does not change may go in a comment.

A comment is justified for:

- a constraint the code does not show: ordering, a value that must match another file,
  a workaround (link the upstream issue).
- a deliberate deviation that looks like a mistake.
- a linter suppression or an intentionally ignored error.

Keep it to one line. Two lines are the exception. If you need more, name the constant or
extract a function, and put the rest in the commit message.

Explain your reasoning in chat, not in the code. This includes the snippets you give me
when guiding a change.

## Writing for non-native English speakers

Everything you write (code comments, docs, commit messages, chat) is read by people whose
first language is not English. Aim at a reader with solid technical English and no feel
for literary English. They should get it on the first pass.

Everywhere:

- One idea per sentence, and write full sentences: subject, verb, object.
- Keep sentences short, roughly 20 words. Split a sentence instead of extending it with
  another clause after a comma, a semicolon, or a colon.
- Prefer the common word: "enough" over "sufficient", "use" over "leverage", "set" over
  "provision", "about" over "on the order of".
- Point first, background after. A reader who stops after the first sentence should still
  have the useful part.

In code comments, and in any other text that lives inside the code, additionally:

- No idioms, metaphors, or figurative language: "a hair above", "buys us", "held there
  by", "lands on". Say the literal thing. Idioms are fine in prose, which means chat and
  documentation, but not next to the code.
- No noun-phrase fragments. Instead of "Share of a newly added slice that ext4 spends on
  its own metadata", write "ext4 uses part of every new slice for its own metadata."
- No inversions or fronted qualifiers. Instead of "A Fraction rather than 0.07: the float
  division can land a hair above an integer", write "Use Fraction, not 0.07, because float
  division can round up."
- Let numbers, units, and identifiers carry the precision. Don't restate them in prose.
- The same applies to names: `metadata_overhead_fraction` reads clearly, `slack_factor`
  does not.

Too literary and too long:

```python
# Share of a newly added slice of a volume that ext4 spends on its own metadata:
# the inode table for the new space, plus two bitmaps per new 128 MiB block group.
# Derived from the densest inode ratio storage_volume permits (4096 bytes per inode,
# held there by its floor assert), where the true figure is 6.2561 %. One constant
# for every volume, so a dense volume is never under-provisioned; a default-ratio
# volume needs only 1.5686 % and simply gets more usable space than it asked for.
# A Fraction rather than 0.07: the float division can land a hair above an integer
# and cost a whole extra GiB in the rounding below.
```

Plain, with the derivation moved to the commit message:

```python
# 7 % covers ext4 metadata for the densest inode ratio (needs 6.2561 %).
# Use Fraction, not 0.07, because float division can round up.
```

## Testing

- For non-trivial code with clear inputs/outputs, write failing tests first, then
  implement to pass them.
- In pytest, prefer plain `def test_xxx():` functions over `class Test...` groupings;
  reach for a class only when tests share mutable state fixtures can't express.
- When a test and the implementation disagree, the implementation is the source of
  truth — fix the test's target (e.g. a wrong monkeypatch), not the code, unless the
  implementation is actually the bug.
- Before asserting a tool/library behaves a certain way (pytest config, linter rules,
  argparse), verify empirically (`--markers`, `--debug-config`, a minimal repro) rather
  than citing documentation, which lags releases.

## Code style: command-line invocations

- Use long option names in scripts, example commands, and documentation: `--recursive`
  not `-r`, `--message` not `-m`, `git commit --all` not `git commit -a`. Long options
  are self-documenting; the next reader does not need a man page to review the line.
- Short options are acceptable only where no long form exists (some BSD/coreutils flags,
  `find -type f`), or in a throwaway one-liner you run yourself and never hand over.
- Once a command outgrows one comfortable line, put one option per line with a trailing
  backslash rather than wrapping mid-flag.

## Code style: variable naming

- Avoid the pattern `for i in projects` and similar. Use descriptive names, e.g.
  `for project in projects`.
- Spell the name out instead of abbreviating it: `volume_group` over `vg`, `connection`
  over `conn`, `directory` over `dir`. This holds for loop variables, parameters, and
  locals alike, and matters most where the value travels beyond a few lines.
- Acronyms and initialisms that are the ordinary word in their domain stay short: `ip`,
  `url`, `id`, `pid`, `http_client`, `smtp_host`. The test is whether the short form is
  what people actually say; an established initialism is fine, a truncation you invented
  for this one file is not.
- If a short name is still the better fit (a tight numeric loop, or matching the
  vocabulary of the library you are calling), expand it in a comment at its first use and
  then stay consistent for the rest of the scope:

```python
# vg: LVM volume group
for vg in volume_groups:
    activate(vg)
```

- Python code should be fully typed and conform to Black's formatting rules.

## Code style: the Zen of Python (PEP 20), applied to all languages

Apply these as judgment calls, not rigid rules.

- **Beautiful is better than ugly.** Prefer clear, well-structured code over clever or
  dense constructions.
- **Explicit is better than implicit.** Name things for what they are. Avoid magic values,
  hidden state, and non-obvious side effects.
- **Simple is better than complex. Complex is better than complicated.** Reach for the
  simplest solution that solves the problem; keep necessary complexity coherent.
- **Flat is better than nested.** Use early returns and guard clauses to keep indentation
  shallow. Prefer explicit `for` loops with a named accumulator over comprehensions and
  generator expressions, even simple ones — each transformation stays separately readable.
- **Sparse is better than dense.** Whitespace and line breaks are free.
- **Readability counts.** Optimize for the next reader.
- **Special cases aren't special enough to break the rules. Although practicality beats
  purity.** Follow conventions consistently; deviate only for a concrete reason, and give
  it in the commit message.
- **Errors should never pass silently. Unless explicitly silenced.** Handle errors
  explicitly; when silencing is intentional, say so with a comment.
- **In the face of ambiguity, refuse the temptation to guess.** Ask when a contract is unclear.
- **There should be one obvious way to do it.** Pick the idiomatic approach for the language.
- **If the implementation is hard to explain, it's a bad idea.** Simplify until it is easy
  to explain.
- **Now is better than never. Although never is often better than _right_ now.** A slightly
  delayed correct solution beats an immediate wrong one.

## Code style: YAGNI (You Aren't Gonna Need It)

Build what the current task needs, and nothing for a future that nobody asked for.

- Implement only the requested behaviour. Do not add features, options, or modes "while
  you are at it".
- No speculative parameters, config flags, Nix options, hooks, or extension points. Add
  them when a real second caller or a second host needs a different value.
- No abstraction for a single use. Write the concrete code first. Extract a function,
  class, or module when the third real use appears, or the second if the copies must
  stay in sync.
- No handling for cases that cannot occur in the current code. Real error paths still
  need explicit handling (see "Errors should never pass silently").
- Do not add a dependency, service, or tool for a need that does not exist yet.
- Do not leave unused code, commented-out code, or empty stubs "for later". Version
  control keeps the history.
- If you see a useful extension, mention it in one line in chat or add it as a `TODO`
  in the plan file. Do not implement it without my approval.
- YAGNI limits scope, not quality. Tests, typing, clear names, and the plan file are
  still required for the code you do write.
