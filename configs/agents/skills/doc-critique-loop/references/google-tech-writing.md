# Google technical writing: review checklist

A condensed checklist from Google's Technical Writing One and Two
(https://developers.google.com/tech-writing) and the developer documentation style guide
highlights (https://developers.google.com/style/highlights). Use it when the pages can't be
fetched, and as a quick reference while reviewing.

## Audience and document
- State who the document is for and what they need to know beforehand (prerequisites).
- Say early what the document covers and what it doesn't.
- Answer the reader's first questions first: what is this, how do I try it, how do I use it.
- Put conditions before instructions ("If you use macOS, first …"), and requirements before the
  procedure.
- Separate audiences: user tasks first, maintainer and internals material later or elsewhere.

## Words
- Define new or unfamiliar terms at first use, or link to a definition.
- Use terms consistently: one name per thing, and never one name for two things.
- Expand acronyms on first use. Avoid ambiguous pronouns ("it", "this", "both") when the referent
  isn't obvious.

## Sentences
- Prefer active voice: name who does what.
- Use one idea per sentence and keep sentences short. Replace vague words with specific ones.
- Cut needless words ("in order to" → "to", "is able to" → "can").
- Avoid vague directions ("see below", "above"): link or name the section.

## Lists and tables
- Use numbered lists for ordered steps, bulleted lists for unordered items, tables for parallel
  facts with several attributes.
- Keep list items parallel in grammar. Introduce a list or table with a sentence.
- Start each step of a procedure with an imperative verb.

## Paragraphs and structure
- Begin each paragraph with its main point. Keep paragraphs focused and short.
- Use task-oriented headings ("Start the VM", not "VM startup") and a consistent heading
  hierarchy. Sections should sit under the heading that actually contains them.

## Code samples and procedures
- Samples must work as shown: complete, correct flags, realistic values, marked placeholders.
- Say what a command does and what output to expect, and how to know a step succeeded.
- Show the minimal configuration that actually works (e.g. include the service it depends on).

## Style highlights
- Write in second person ("you"), present tense, conversational but precise.
- Use American spelling, sentence case for headings, and serial commas.
- Put UI elements in bold and code (commands, file names, options) in code font.
- Write accessible, inclusive text: descriptive link text, no "click here", no idioms that
  don't translate.

## Accuracy (not in Google's guide, but the most valuable check)
- Do the numbers agree between sections (timings, sizes, ports, defaults)?
- Does each option, flag and default match the code?
- Are caveats stated where readers will hit them, not buried in maintainer notes?
- Does the doc claim anything untested (platforms, performance)?
