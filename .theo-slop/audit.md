# Stage 1 audit

Full review of all three Lisp modules and all 15 Cort tests. Findings require independent verification before edits.

## 1. Bug in orglyth.el:46-51

The macro evaluates APPEND once to choose order and once per item. With a fresh special destination, '(a b) and (progn (setq calls (1+ calls)) t), Emacs reports three calls. A changing value can mix prepend and append. Bind the argument once and test the call count.

## 2. Test portability in test/orglyth-tests.el:88-90

The new HTML assertion requires a group or other read bit. With umask 077 the staged mode inherited at orglyth-html.el:128-135 lacks both. Only custom-source-and-republish errors. Specify a fixture mask for this expectation and test restrictive defaults separately.

## 3. Test isolation in test/orglyth-tests.el:350-362

The export fixture binds org-latex-listings only. With jlisting.sty available and org-latex-src-block-backend bound, orglyth-latex.el:125-129 sets the latter outside the fixture. Check its value after the test with a stubbed successful lookup.

## 4. Duplication in test/orglyth-tests.el:352-361,378-386

Both LaTeX tests repeat the same exporter bindings except for backend handling. A shared fixture could isolate the active backend and keep the two distinct assertions.

## 5. Duplication in orglyth-latex.el:79-91

The two class definitions repeat five identical heading pairs. Compare both exported classes before considering a shared template with independent copies.

## 6. Duplication in orglyth-latex.el:122-137

Three style probes repeat the nonempty output check and package insertion. Only jlisting changes the backend. Preserve that distinction and insertion order.

## 7. Comment in orglyth.el:37-40, orglyth-latex.el:36-39

The functions and option frags banners only label the adjacent definitions. Their docstrings already identify their purposes.

## Coverage

Each test checks observable behavior. No unconditional passes, redundant wrappers, proven dead paths or fixed sleeps appear. The old export alias is public compatibility surface. The publishing adapter supplies Org's callback signature. Destination validation covers both whole-build preflight and individual replacements.

## Native baseline

Emacs 30.1 with bundled Org 9.7.11 runs Cort directly from source. The VM lacks a preinstalled Emacs and Keg. Debian packages extracted under /tmp/a26843 supply Emacs. The Makefile build and lint steps are outside these timings. See baseline.json for dependency revisions and process times. The 022 series passes 150/150 test executions with median 3515.800294 ms and no observed flakes. The 077 control exits 255 with 14 passes and one error. Some later timings overlap the first performance screen.
