---
name: emacs-buffer-editing
title: Emacs Buffer Editing
description: Work with live Emacs buffers, regions, point, narrowing, and window-local editing state.
type: instruction
tools: ["emacs_read", "emacs_eval_live", "read_file"]
capability: true
source: builtin
source-name: emacs
features: ["emacs"]
prompt-keywords: ["buffer", "region", "point", "mark", "window", "narrow", "selected text"]
disclosure: suggested
risk: low
---

# Emacs Buffer Editing

When the task is about live buffer state, prefer Emacs-native buffer operations over shell text processing. Respect point, mark, narrowing, major mode, and buffer-local state.

Use `read_file` with `source=live-buffer` when a known file-visiting buffer's live text is needed,
including unsaved edits. Use `read_file` with `source=disk` after saving a
file-visiting edit target. Use `edit_buffer` for the non-file target supplied
by the interactive edit Action. Use `emacs_eval_live` for editor operations
that require arbitrary evaluation and have the user's approval.

Inspect before editing, and use `save-excursion` / `save-restriction` where appropriate.
