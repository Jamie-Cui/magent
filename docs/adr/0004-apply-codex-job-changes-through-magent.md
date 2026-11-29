# Apply Codex job changes through Magent

**Accepted on 2026-11-25**

Codex jobs currently start in the parent project's directory and use their own workspace tools. Direct writes let Codex finish an edit in one turn, but put file revisions and unsaved Emacs buffers outside Magent's edit checks. Magent will apply proposed changes from Codex jobs to the current workspace so it can enforce those checks at the point of application.

For a file-visiting buffer the user explicitly asks to edit, Magent saves the buffer first and uses the saved file as the basis for the edit. If a project-wide task discovers another file with a modified visiting buffer, Magent asks before saving it and can continue independent work. An edit targeting a buffer with no visited file takes place in Emacs.
