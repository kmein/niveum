---
name: "doc-critique-loop"
description: "Improve or re-author documentation (README, guides, design docs, user manuals) in iterative rounds: a writer agent with full project context revises the doc, and a fresh, independent critic agent reviews each draft against Google's technical writing guide and checks its claims against the code, until the critic says no further round is needed. Use this whenever the user asks to improve, polish, rewrite or review documentation 'iteratively', 'with a critic', 'in several passes', 'per Google's tech writing guide', or wants a doc made clearer and more accurate, even if they don't name this workflow. Not for one-off typo fixes or writing code comments."
---

# Documentation critique loop

Two roles improve a document over several rounds:

- **Writer**: rewrites the document. It needs the project's context so every claim it writes is
  true, so it is a *fork* of the current session (or, without forks, a fresh agent with a
  thorough briefing).
- **Critic**: reviews each draft. It must be *independent*, so it is a **fresh agent every round**,
  with no knowledge of the writer's reasoning or of earlier critics' conversations. Independence
  is the point: a critic that shares the writer's assumptions misses the same gaps.

You are the **coordinator**: you brief both, carry findings from critic to writer, add facts only
you know, and decide when to stop. Both agents run in the background, so you can keep working on
something else meanwhile; you'll be notified when each finishes.

## Workflow

1. **Scope.** Settle the target doc, its audience, and any content that must be added or kept
   (new features, caveats, things not to claim). Ask the user only if this is unclear.
2. **Draft 1.** Launch the writer in the background with the writer prompt from
   `references/prompts.md`. It edits only the doc, verifies facts in the code, and ends with
   "Draft 1 ready" plus its main structural decisions.
3. **Critique.** When a draft is ready, launch a **new** critic agent in the background with the
   critic prompt (round 1, or round N, which includes the previous findings to check). It reads
   the guide (`references/google-tech-writing.md`, and fetches the web pages if it can), reviews
   the draft, spot-checks claims and code samples against the repository, and returns numbered
   findings with severity, location, the violated guideline and a concrete rewrite, then a verdict
   on whether another round is warranted.
4. **Forward.** Send the findings to the *same* writer (SendMessage resumes it with its context),
   using the forward template. Before forwarding:
   - drop or correct findings you know are wrong;
   - add facts you learned meanwhile, e.g. test results, fixed bugs, or behaviour you observed
     (the writer can't see your other work);
   - tell the writer it may reject points, but must give a reason.
5. **Repeat** steps 3–4. Stop when the critic says another round isn't needed, when the findings
   are only minor, or after three critic rounds. The marginal value of later rounds drops quickly
   and the doc starts to churn.
6. **Final check.** Read the result yourself: heading outline (`grep -n '^#'`), the sections that
   changed most, and every command or config sample that was touched in the last round. Fix
   small issues directly rather than starting another round.
7. **Report** to the user: number of rounds, the main problems each critic found, what the writer
   rejected and why, remaining caveats. Don't commit unless the user asks.

## Why it's set up this way

- **The writer is a fork, the critic is fresh.** The writer needs to know what is true (code,
  decisions, test results); the critic needs to read the doc like a newcomer would. Mixing the two
  roles in one agent loses either accuracy or perspective.
- **A new critic each round, but with the previous findings.** A fresh critic notices new
  problems; the list of earlier findings lets it confirm they were fixed rather than re-raising
  them. Ask it to answer each earlier point briefly before giving new findings.
- **Accuracy beats style.** In practice, the most valuable findings are factual: contradictory
  numbers in different sections, config snippets that would silently not work (a service enabled
  without the proxy it needs, a timeout too short for real latency), ambiguous names (one name for
  two different things), commands that need flags the doc omits. Make the critic check claims
  against the code and run cheap read-only commands (`--help`, building or evaluating a sample)
  where possible.
- **Writer edits only the doc.** If a critique exposes a real bug in the code or config, the writer
  reports it, and you fix it and tell the writer the outcome.
  Docs that paper over a bug are worse than a fixed bug.
- **Cap the critic's output** (about 10–15 findings, under 900 words, most important first). Long
  reviews bury the important points, and the writer starts making trivial edits.

## Adapting

- **Several docs:** run one writer per doc, and give the critics all of them so they can check
  consistency between docs.
- **Other style guides:** swap the reference (Microsoft Writing Style Guide, a project's own
  CONTRIBUTING.md). Keep the rest of the loop.
- **No subagents** (e.g. claude.ai): alternate the roles yourself, and before each critique
  re-read the doc from the top as if new to the project. It's weaker than true independence, so
  say so in the report.
