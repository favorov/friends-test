Hi Hugo (@Bisaloo), hi Lori (@lshep),

I would like to resume the review of friends.test and ask you to reopen this
issue. It was closed for inactivity before I answered, and I am sorry for the
silence: I was travelling and did not notice the emails, and with each version
it seemed better to wait until everything was ready.
Five tagged versions have gone in since: `0.99.21` to `0.99.25`.
Changes beyond the review, some of which change results, are listed in
`NEWS.md`.

Versions 0.99.21–0.99.25 are now on the default (`devel`) branch of
<https://git.bioconductor.org/packages/friends.test> (as well as on my
<https://github.com/favorov/friends.test>).

They were pushed while the issue was closed.
Please let me know whether I should push 0.99.26 to run the build.

The list of answers is at the end of this comment.

---

## A correction to tests

`tests/testthat.R` held only `test_package("friends.test")`,
which under R CMD check ran no tests at all.

The call is `test_check()` now, and `R CMD check` runs 282 tests.

---

## README

Bioconductor installation instructions added.

## DESCRIPTION

* **`Title`** is the title of the paper now, `Rank-Based Method for Feature
  Selection in Interaction Matrices`; the old catchy one stays in the vignette.
* **`Description`** says what the package does rather than how it works, and
  opens with the question it answers.
* **`Authors@R`**: one role per co-author, and `fnd` for NIH grant P30CA006973.
  **`Date`** and **`Packaged`** removed.
* **Dependencies**: `rtlr`, imported only to print the startup message in Yiddish,
  is gone, and with it `devtools` and `markdown`.
* **`biocViews`**: `GeneRegulation` and `Clustering` join `Annotation` and
  `StatisticalMethod`, both suggested by `BiocCheck` from the new text.
* **`URL`** lists the preprint and the repository.

## Terminology

* The input matrix is now called an interaction matrix throughout the
  documentation, as in the manuscript;
* the term `attention` for the matrix is no longer used;
* the `attention` argument of `row_int_ranks()` is now `A`.

## NAMESPACE

**Dots in exported names.** Gone, in favour of `snake_case`, which the internal
helpers already used:

| was | is |
|---|---|
| `friends.test()` | `friends_test_ks()` — see below |
| `friends.test.bic()` | `friends_test_bic()` |
| `row.int.ranks()` | `row_int_ranks()` |
| `unif.ks.test()` | `unif_ks_test()` |
| `best.step.fit()` | `best_step_fit()` |
| `best.step.fit.bic()` | `best_step_fit_bic()` |
| `step.fit.ln.likelihoods()` | `step_fit_ln_likelihoods()` |
| `step.fit.ln.likelihoods.fullmesh()` | withdrawn from the API |

Source, man and test file names follow, with the `.R` extension.

**Which functions are exported.** Eight, one of them new: `friends_test()` is
the entry point for both branches, `mode = "ks"` (default) or `mode = "bic"` —
it was quite strange that the function carrying the package's name was only one
of two peers.
`step.fit.ln.likelihoods.fullmesh()` is unexported; in fact, it did not work.

## Vignette

`BiocStyle::html_document`; an Installation section, `eval = FALSE`;
`###` subsections instead of `\paragraph{}`;
`noquote()` removed.

## Package data

The object is now reasonably documented.

## Unit tests

Coverage is now 100%.

## R code

* **`paste` in condition signals.** Fixed.
* **`options()` without restoration.** `cli.progress_show_after`, which
  `.progress = TRUE` sets, is restored with `on.exit()`.
* **Partial matching of `max.friends.n`.** Removed. `"all"` and `NULL` remain;
  `"al"`, `"a"` and `NA` do not.
* **Wrong messages.** A message of `step_fit_ln_likelihoods()` referred to a
  `Rows_no` parameter it never had, and the error for a non-integer rank shared
  its message with the one for a rank below one. Both fixed.

**Code repetition.** Three kinds, all gone.

`unif_ks_test()` ran the same test twice, on ranks mapped to the unit
interval and on the data-based interval, and discarded the first result,
which made no sense. Moreover, the second jitter could move points out of
the interval. Fixed; in 0.99.24 the jitter was removed altogether.

`best_step_fit()` and `best_step_fit_bic()` share the code that searches for
the best split and returns it. What was duplicated is now a function call.

Each main function contained all of its per-row code twice, once for `cli`
and once for `BiocParallel`. Fixed.

---

## The questions answered rather than changed

**`integer(0L)` in `best_step_fit_bic()`.** It keeps the type of
`columns.on.left` when there are no friends; it would be `NULL` otherwise.

**Dots in argument names.** I kept them. The guideline asks to avoid the dot
in function names because of S3 dispatch, the arguments are not mentioned, and
the dotted style follows base R and `stats`: `p.adjust.method`, for example, is
spelled as in `stats::pairwise.t.test()`. If renaming is required, I will do it
in the next round.

**`SharedObject` and `mori`.** The question was about the construction that
sends a function to the `BiocParallel` workers: its environment is replaced by
the global one, and on the worker it sets the parent's library paths before
calling into `friends.test`. In 0.99.25 it is the internal `.ft_map_rows()`,
<https://github.com/favorov/friends.test/blob/0.99.25/R/biocparallel-utils.R#L68-L111>,
the one place all row-wise stages of both branches go through.

Both `SharedObject` and `mori` share *data* between workers; this construction
solves a different problem: loading the package on a worker under
`R CMD build` and `R CMD check`.

**The startup message.** `rtlr`, the package imported to print it, is gone;
the message is in English now and is printed only when `interactive()`.

---

## The remaining NOTES

`R CMD check` is clean; under `--as-cran` two NOTEs remain: "New submission",
and `V8` not being installed here. `BiocCheck` gives 0 ERRORS, 0 WARNINGS and
five NOTES:

* **Function length**: four functions are over 50 lines. What is left in each is
  the per-row body handed to `.ft_map_rows()`; extracted, it would need the same
  treatment as above and would gain nothing.
* **Line length** and **indentation**: in the files `roxygen2` generates, `man/`
  and `NAMESPACE`; there are none in `R/`.
* **`suppressWarnings()`**: one call, in `unif_ks_test()`. On a tied sample
  `ks.test()` warns that it uses the asymptotic Kolmogorov law, which is what I
  ask for explicitly; the warning cannot be matched by its text, which is
  translated.
* **Mailing-list subscription**: `BiocCheck` cannot verify it without
  credentials.


## The checklist, item by item

Every unchecked item of the review, in its order, with where the answer is.

**README file**

* Bioconductor installation instructions — added; see *README*.

**The DESCRIPTION file**

* `Title` — the title of the paper now; see *DESCRIPTION*.
* `Description` — says what the package achieves and when to use it; see
  *DESCRIPTION*.
* `Authors@R`, both `"aut"` and `"ctb"` (your remark) — one role per co-author.
* `Imports`, a heavy package only for the startup message — `rtlr` is gone.
* `fnd` entry — added, NIH grant P30CA006973.
* `Date` and `Packaged` — removed.

**The NAMESPACE file**

* Dots in function names — gone, `snake_case`; the table under *NAMESPACE*.
* Only relevant functions exported — `step.fit.ln.likelihoods.fullmesh()` is
  unexported. `best_step_fit()`, `best_step_fit_bic()` and
  `step_fit_ln_likelihoods()` stay exported: a user can call them to inspect
  particular row(s) of the ranked interaction matrix rather than run the
  default row-by-row procedure.

**Vignette**

* `BiocStyle` — `BiocStyle::html_document`.
* *Installation* section — added, `eval = FALSE`.
* Table of contents, `\paragraph{}` — `###` subsections, `toc_depth: 3`.
* Disabled code block (lines 18–26) — the inline `` `r ...` `` calls are one
  `include = FALSE` setup chunk; the date is in the YAML header.
* Indented code blocks rendered verbatim — the indentation is removed, every
  block is executed.

**Man pages**

* Data man page, licence — added; see *Package data*.

**Package data**

* Documentation of the example data — rewritten; see *Package data*.

**Unit tests**

* Coverage — 75.57% to 100%; see *Unit tests*.

**R code**

* `BiocCheck`, `paste` in condition signals — fixed; see *R code*.
* `options()` reset (your remark) — `on.exit()`; see *R code*.
* `shareObject` or `mori` — answered; see *The questions answered rather than changed*.
* Code repetition, `unif.ks.test()` — the duplicate test is removed; see
  *R code*.
* Code repetition, `best.step.fit.bic()` and `best.step.fit()` — a shared core;
  see *R code*.
* Partial matching of an argument — removed.
* Argument names in error messages — fixed.

**Additional comments**

* `noquote()` in the vignette — removed.
* `integer()` in `best.step.fit.bic()` — needed; see *The questions ...*.
* Startup message — printed only when `interactive()`; see *The questions ...*.
