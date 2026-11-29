# Consolidate capabilities into skills

**Accepted on 2026-11-26**

Magent's bundled skills already define their automatic matching rules in `SKILL.md`. Standalone capabilities let authors group multiple skills under one rule or set activation policy in a separate scope, at the cost of a second definition and registry. Magent will make automatic matching part of the Skill model and retire standalone capabilities.

Magent will use the [Codex skill policy](https://developers.openai.com/codex/skills) in `agents/openai.yaml`. `policy.allow_implicit_invocation` defaults to `true`. Setting it to `false` leaves explicit invocation available. Implicit invocation still requires a request match and the skill's required tools to be available in that scope.

Retiring `CAPABILITY.md` changes the extension contract. Before cutting over, verify that existing definitions can preserve their scope, grouped selection, and activation behavior when migrated to skills. Resolve any behavior the new model cannot represent before removing the old loader.

## Cutover

Magent reads `policy.allow_implicit_invocation` from `agents/openai.yaml` for the effective skill in the current scope. The existing resolver applies the policy to each skill in a matched group before selecting instructions.

A rule owned by one skill lives in its `SKILL.md`. Shared rules live in `activations.json` at the skill root. Each entry names one rule and lists the skills it can select in a single activation slot. A project rule can override the trigger for that name while referring to user instructions by skill name. This keeps scope and selection policy independent from instruction ownership.

The runtime loads rules from skill roots. The one-way exporter reads legacy files in the supplied load order and prints JSON using the same field names, with the Markdown body stored as `notes`. Exported activations use the destination skill root's scope. The exporter leaves the source files available for comparison. The resolver and its existing inspection commands use the same rule names and matching policy after the cutover.
