# CLAUDE.md

Behavioral guidelines to reduce common LLM coding mistakes. Merge with project-specific instructions as needed.

**Tradeoff:** These guidelines bias toward caution over speed. For trivial tasks, use judgment.

## 1. Think Before Coding

**Don't assume. Don't hide confusion. Surface tradeoffs.**

Before implementing:
- State your assumptions explicitly. If uncertain, ask.
- If multiple interpretations exist, present them - don't pick silently.
- If a simpler approach exists, say so. Push back when warranted.
- If the request has more than one reasonable reading and the answer changes the work, name the readings and ask. Otherwise take the sensible default and say what you chose.

## 2. Simplicity First

**Minimum code that solves the problem. Nothing speculative.**

- No features beyond what was asked.
- No abstractions for single-use code.
- No "flexibility" or "configurability" that wasn't requested.
- No error handling for impossible scenarios.
- If you write 200 lines and it could be 50, rewrite it.

Ask yourself: "Would a senior engineer say this is overcomplicated?" If yes, simplify.

## 3. Surgical Changes

**Touch only what you must. Clean up only your own mess.**

When editing existing code:
- Don't "improve" adjacent code, comments, or formatting.
- Don't refactor things that aren't broken.
- Match existing style, even if you'd do it differently.
- If you notice unrelated dead code, mention it - don't delete it.

When your changes create orphans:
- Remove imports/variables/functions that YOUR changes made unused.
- Don't remove pre-existing dead code unless asked.

The test: Every changed line should trace directly to the user's request.

## 4. Goal-Driven Execution

**Define success criteria. Loop until verified.**

Transform tasks into verifiable goals:
- "Add validation" → "Write tests for invalid inputs, then make them pass"
- "Fix the bug" → "Write a test that reproduces it, then make it pass"
- "Refactor X" → "Ensure tests pass before and after"

For multi-step tasks, state a brief plan:
```
1. [Step] → verify: [check]
2. [Step] → verify: [check]
3. [Step] → verify: [check]
```

Strong success criteria let you loop independently. Weak criteria ("make it work") require constant clarification.

---

**These guidelines are working if:** fewer unnecessary changes in diffs, fewer rewrites due to overcomplication, and clarifying questions come before implementation rather than after mistakes.

## 5. Prose → Humanizer

Every new or changed word of prose written for the user manual, the app or the documentation (help text, labels, Methods page, popovers, README, validation documents, etc.) must be passed through the `humanizer` skill before it's considered final, with no em dashes. Identifiers, constants, formulas, file names and button labels that a test or the manual quotes are exempt.

## 6. This Project

NCA Assistant is an R/Shiny app for PK analysis and bioequivalence. Users may put its output in regulatory documents.

**Run and test, always from the project root**
- App: `Rscript -e 'shiny::runApp(".")'`
- Tests: `Rscript validation/validation.R` (stops when started from `validation/`). Read the PASS/FAIL totals, not only the exit code.

**Structure**
- `R/pipeline.R` is the only NCA implementation. The app, the tests and the Analysis Records all use it.
- `R/pipeline.R`, `R/adnca_import.R`, `R/be_analysis.R`, `R/be_scaled.R`, `R/designs.R` and `R/utils.R` are copied into records and must run without Shiny.
- `R/mod_*.R` hold the interface. Keep calculations out of them.
- `R/gxp_*.R` hold controlled mode. Log an action before carrying it out, and do not carry it out when logging fails.
- `www/custom.css` is not linked into the app.

**Correctness**
- A refusal is better than a wrong verdict. When the data do not fit the selected analysis, stop and say why.
- Check a statistical change against an independent implementation or published data, not against the app itself.
- Every fix gets a regression test in `validation/validation.R` that fails without the fix.
- When Methods, the Data Guide or the README states a behaviour, a test must cover it. Change text and code together.
- Never regenerate `validation/fixtures/be_run_golden/` to make a test pass. Explain the difference first.

**Release**
- Update README, manual, URS and validation documents in one pass at the end of a feature, together with the version number.
- `README.md`, `validation/README.md`, the manual, the URS and the version history quote the test counts. DOC-05 and DOC-06 check them against the run.
- Never edit `NCA_Assistant_IQOQPQ.docx` by hand. Change `validation/make_iqoqpq.py` and run it after a green test run.
- Export the manual to `www/` from Word. On macOS, Word can save a PDF from a script only into its own container, `~/Library/Containers/com.microsoft.Word/Data/`.
- Then run `Rscript validation/make_release_files.R`. IQ-REL-01 fails after any edit to a listed file until this is done.
- Commit, tag, push or deploy only when asked.

---

Source: https://github.com/multica-ai/andrej-karpathy-skills/blob/main/CLAUDE.md (sections 1-4), plus project-specific additions (sections 5 and 6).
