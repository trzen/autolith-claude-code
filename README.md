# Autolith Claude Code

This is an Autolith lode that adds a `claude-code` provider. It allows you to
use Claude models using your subscription inside of Autolith. It does this by
running the messages through your installed (and signed-in!) Claude Code.

## How to use

Loading the lode directly from the repo, add this to `~/.config/autolith/init.lisp`:

```lisp
(declare-lode :system "autolith-claude-code"
              :source '(:git "https://github.com/trzen/autolith-claude-code.git"
                        :ref (:tag "v0.1.0")))
```

Alternatively, clone the repository somewhere, then add this to `~/.config/autolith/init.lisp`:

```lisp
(declare-lode :system "autolith-claude-code"
              :source '(:file "/path/to/autolith-claude-code/"))
```

Restart Autolith and choose a model:

```lisp
(model "claude-code/claude-opus-5-6")
```

> [!NOTE]
> The lode works by using Claude's existing signed-in user. There is no
> built-in authentication inside Autolith.

You can fetch what models are available to you using `(models)`. Using
`(status)` or `(usage)` shows what's left of your plan's limits.

| Setting | Use |
|---|---|
| `AUTOLITH_CLAUDE_EXECUTABLE` | Path of `claude` when it is not on `PATH` |
| `CLAUDE_CONFIG_DIR` | Use the login in another Claude configuration directory |
| `autolith-claude-code:*allow-extra-usage*` | Set to `t` to go on when Anthropic bills requests as extra usage. By default the next request is refused |
| `autolith-claude-code:*startup-timeout-seconds*` | Seconds to wait for CLI startup/resume (default `30`) |
| `autolith-claude-code:*replay-timeout-seconds*` | Seconds to wait for each replayed history message (default `30`) |
| `autolith-claude-code:*usage-cache-seconds*` | Seconds to cache `(status)`/`(usage)` rate limits per account (default `60`) |

## How it works

Each conversation keeps one `claude` process running where we send messages to.
We disable Claude's own tools, so that Claude uses Autolith's.

Your conversations are still going through Claude Code, so they are stored in
`~/.claude/projects` (child agents and inference frames are not stored). This
lode additionally keeps an index of recent resume points in
`~/.cache/autolith-claude-code`, which you can delete at any time.

A process stops after an hour without requests, or five minutes for child agents
and inference frames. At most eight idle processes wait at the same time, at
about 150 MB each.

After compaction, an edited reply or a change of model, there is nothing to
resume. We then start a new process (and thus a new conversation) which gets
the history again.

## Tests

Run the self-contained test suite (doesn't use your subscription):

```lisp
(asdf:test-system :autolith-claude-code)
```
