# Stage 2 independent disproof

Reviewed commit `a46a3438c05b403666d573ffb982701ae6775236`. Two findings survived, five were disproved and none were vetoed.

## 1. Macro argument evaluation (survived)

`orglyth.el:46-51`

With a special destination initially (old), source '(a b), calls initially zero and APPEND (= (cl-incf calls) 1), the macro returned the destination symbol but made three calls and produced (b a old). The initial true value selected forward traversal. Both insertions then prepended, reversing the promised order. The LaTeX callers omit APPEND or pass literal t, so they mask the public macro bug. Evaluate APPEND once in a fresh binding. Retain the signature, order, duplicate suppression and symbol return.

## 2. New HTML permissions (survived)

`test/orglyth-tests.el:88-90`

Fresh Cort processes with an after-advice recording installed modes passed 15/15 under umask 022 (new 0644, replacement 0640). Under 077, new HTML was 0600 and only orglyth-tests-custom-source-and-republish errored, before the replacement check (14/15). The 0044 mask has no matching bits. orglyth-html--install-file uses the staged mode for new files and the target mode for replacements (orglyth-html.el:128-135). Control and restore default file modes in the fixture, cover restrictive creation separately and retain the 0640 check. Leave production permissions intact.

## 3. LaTeX backend isolation (disproved)

`test/orglyth-tests.el:350-362`

With an outer verbatim backend, stub executable-find to find kpsewhich and return a path only for jlisting.sty from shell-command-to-string. Evaluating the actual export fixture gave listings inside initialization, (t t) for its assertions and verbatim afterward. indirect-variable resolves org-latex-listings to org-latex-src-block-backend. The dynamic binding covers both. Emacs 27.1 ox-latex.el defines the old option directly. The emacs-31 and master org-compat.el sources retain the alias dating to Org 9.6.

## 4. Exporter fixtures (disproved)

`test/orglyth-tests.el:352-361,378-386`

The shared bindings isolate exporter state. One test renders jsarticle and checks graphicx multiplicity. The other selects a backend via cl-progv and mocks style discovery to check its value and package membership. Finding 3 supplies no leak to fix. Extracting a helper solely for similar bindings adds indirection without verified benefit.

## 5. Class headings (disproved)

`orglyth-latex.el:79-91`

Inspected the initialized org-latex-classes entries. Both have five equal numbered and starred heading pairs from section through subparagraph, under distinct jsarticle and beamer declarations and options. Org consumes both tables. A shared mutable tail could couple downstream changes and copying a template offers no demonstrated gain.

## 6. Optional style probes (disproved)

`orglyth-latex.el:122-137`

With all probes successful the package tail was jlisting, listingsextra, listingssetup in that order. The backend test also passed with only jlisting found. Each lookup gates a different package and only jlisting selects the backend and clears options. The repeated condition alone does not justify rewriting these branches.

## 7. Section comments (disproved)

`orglyth.el:37-40, orglyth-latex.el:36-39`

The short banners label the macro and option sections. Their overlap with adjacent docstrings is cosmetic. Removing them would be style-only churn.

## Verification and scope

- Ran source tests on Emacs 30.1 and Org 9.7.11 with the Cort and ansi revisions in baseline.json. Other Emacs versions were not executed. No fixed sleeps or timeout victims were found.
- Recomputed the ten paired log ratios in 10wh.md. The geometric mean speedup is 1.215445x with a 95% lower endpoint of 1.137578x, below 1.5x. Skipping the index also deprives orglyth-html--link of renamed targets exercised by file, ID and compound extension tests.
- ci.yml builds once per matrix leg via make test. Only 31.1 lints. Both action tags match actions.lock. Cancellation depends on overlapping jobs and cache savings are unproven. No workflow or lock changes are warranted.
- Keep all symbols in api-surface.before.txt, including the compatibility alias, HTML backend, commands, options and LaTeX initializer. No source, test or workflow edits.
