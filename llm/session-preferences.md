# Claude Code and Codex session preferences

Proposal for the dotfiles. Use the current checkout for routine work, keep scratch files inside it, and require consent for exceptions. Repositories that already use the `.bare` layout keep their sibling checkouts. Start with the local CLIs on `heap`, then carry the shared defaults to other hosts through Home Manager.

## Current setup

- Home Manager renders `~/.claude/settings.json` from [home-manager/dev.nix](../home-manager/dev.nix). There is already a personal `~/.claude/CLAUDE.md` with GitHub writing conventions. Preserve that text when adding the shared preferences.
- The [Codex Home Manager module](../home-manager/llm/codex.nix) links `~/.codex/config.toml` to a mutable, host-specific file so Codex can persist its settings. The [heap config](../machines/heap/codex-config.toml) uses `workspace-write`, `on-request`, and `auto_review`.
- In this checkout, `git rev-parse --path-format=absolute --git-common-dir` resolves to `dotfiles/.bare`. The container directory's `.git` points to `.bare`, and `heap`, `main`, and the other checkouts are siblings of `.bare`. The [ignore file](../.gitignore) already covers `tmp/`.

## Global instructions

Keep one copy of the following text in the dotfiles. Install it as `~/.codex/AGENTS.md` and include it in `~/.claude/CLAUDE.md` through Home Manager. Bring the existing Claude writing conventions into the managed file before activation to avoid clobbering the current file. [Codex global instructions](https://learn.chatgpt.com/docs/agent-configuration/agents-md#create-global-guidance) · [Claude Code user instructions](https://code.claude.com/docs/en/memory#choose-where-to-put-claudemd-files)

> Work in the current checkout. Reuse an existing checkout when the task calls for a different branch. Create a Git worktree only if I explicitly request or approve it. Follow the repository's layout for approved worktrees.
>
> Put temporary files in `tmp/` or `scratch/` at the current checkout root. Prefer an ignored directory. For tools that honor `TMPDIR`, set it to that directory's absolute path for the command. Ask before using `/tmp`.

## Temporary files and approval

### Codex

Add this table to the host config alongside `sandbox_mode = "workspace-write"`.

```toml
[sandbox_workspace_write]
exclude_slash_tmp = true
exclude_tmpdir_env_var = true
```

The workspace grant still allows writes to checkout-local `tmp/`. Keep `approval_policy = "on-request"`. Set `approvals_reviewer = "user"` if exceptions require personal consent. The current `auto_review` delegates eligible approvals, and switching reviewers affects all eligible approvals. Check the effective sandbox in a fresh session, especially on a client that supplies a managed permissions profile. [Codex configuration reference](https://learn.chatgpt.com/docs/config-file/config-reference) · [Codex permission profiles](https://learn.chatgpt.com/docs/permissions)

### Claude Code

Extend the existing Home Manager settings with `sandbox.enabled = true` and `sandbox.filesystem.denyWrite = ["/tmp"]` for Bash subprocesses. Configure `permissions.ask = ["Edit(//tmp/**)"]` for direct file edits. The double slash anchors the edit pattern at the filesystem root. If shell exceptions should prompt, use Manual mode with unsandboxed retries enabled and check that existing Bash allow rules do not preapprove the retry. Approving it grants the whole command unsandboxed access. [Claude Code sandboxing and retries](https://code.claude.com/docs/en/sandboxing#the-unsandboxed-retry-escape-hatch) · [Claude Code path rules](https://code.claude.com/docs/en/permissions#how-path-patterns-match)

Claude sets a sandbox-specific `TMPDIR`. Start with an explicit per-command `TMPDIR` for tools that need it. If the client's own temporary files also need to move, evaluate `CLAUDE_CODE_TMPDIR` separately. Claude can fall back to the system temp directory for sandboxed subprocesses when the override path is long. [Claude Code temporary directories](https://code.claude.com/docs/en/sandboxing#temporary-directories) · [Claude Code environment variables](https://code.claude.com/docs/en/env-vars)

Use the filesystem sandbox for path enforcement. A `PreToolUse` hook can inspect or gate a visible command, while the sandbox also covers paths chosen at runtime by scripts and subprocesses. [Codex hook coverage](https://learn.chatgpt.com/docs/hooks#tool-coverage) · [Claude Code filesystem isolation](https://code.claude.com/docs/en/sandboxing#filesystem-isolation)

## Repositories with sibling worktrees

Add the convention to the `AGENTS.md` of each repo that uses it. For these dotfiles, point agents to `git worktree list` to find existing checkouts and to the Git common directory to identify the `.bare` container. An approved new worktree belongs beside `.bare`. Use the repository's documented layout when working elsewhere. Claude can load the repo's `AGENTS.md` directly on supported versions or through an `@AGENTS.md` import in a project `CLAUDE.md`. [Claude Code project instructions](https://code.claude.com/docs/en/memory#agentsmd)

Start either CLI in the chosen checkout. In Codex desktop, choose **Local** to use that checkout. Codex-managed worktrees live under `$CODEX_HOME/worktrees`. For Claude's built-in `--worktree` flow, add repo-scoped `WorktreeCreate` and `WorktreeRemove` hooks only if that flow needs to create and clean up sibling checkouts. Claude's worktree hook covers native creation. Shell `git worktree add` calls go through the Bash tool. A skill is useful if creating or bootstrapping this layout becomes a repeated workflow across repos. [Codex desktop worktrees](https://learn.chatgpt.com/docs/environments/git-worktrees) · [Claude Code worktree hooks](https://code.claude.com/docs/en/hooks#worktreecreate)

## Checks before rollout

1. Evaluate the Home Manager configuration and check the generated global instructions and client settings. In fresh sessions, confirm each client loads the shared instructions and Claude still loads the existing writing conventions.
2. From both an ordinary clone and the `heap` checkout, confirm a test command can write under the checkout's `tmp/` using an absolute `TMPDIR`. Run from a nested directory too so the path resolves to the checkout root.
3. Verify that a direct `/tmp` shell write and a subprocess write to `/tmp` both fail inside each sandbox. Verify that a denied approval leaves the test file absent and that the intended reviewer receives a one-off exception request. Check Claude's direct edit prompt separately. Use a unique disposable path if testing an approved exception.
4. Confirm ordinary tasks stay in the starting checkout. In a disposable repo with the `.bare` layout, confirm that explicitly approved worktree creation uses a sibling directory and that any custom cleanup handles only the worktree it created.
