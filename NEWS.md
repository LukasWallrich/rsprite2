# rsprite2 0.3.0

This release corrects errors in version 0.2.1 that could give wrong answers in ordinary use. Two kinds of results were not affected in a systematic comparison of both versions: whether positive means pass `GRIM_test()`, and GRIMMER rejections with positive means if the number of observations multiplied by the number of items was at most 10 to the power of the reported decimal places (e.g., up to 100 observations on a single item with means reported to two decimal places).

## Results from version 0.2.1 that are worth rechecking

* **GRIMMER rejections when several exact means could lie behind the reported mean.** `GRIMMER_test()` considered only one of them, and thus declared possible SDs impossible. This mostly concerns means reported to fewer decimal places than the SD. For example, `GRIMMER_test(mean = 3.4, sd = 1.23, n_obs = 40)` returned `FALSE`, although samples with these statistics exist. (If the mean was reported as 3.40, the rejection was correct. Please set `m_prec = 2` in such cases when rechecking.) It could also happen, though rarely, with equally precise statistics if the number of observations multiplied by the number of items exceeded 10 (means with one decimal place) or 100 (means with two decimal places). `set_parameters()` refused such statistics for the same reason.
* **Rejections of negative means.** Unless `m_prec` was specified, `GRIM_test()`, `GRIMMER_test()` and `set_parameters()` misread the number of decimal places of negative means and therefore rejected many that are possible.
* **Histograms.** `plot_distributions()` left out the bars for the lowest and highest scale values and sometimes combined neighbouring responses, so that floor and ceiling effects were hidden. Histograms now show the exact frequency of every response (#5).
* **Restrictions written with trailing zeros.** A restriction such as `restrictions_exact = list("3.00" = 0)` was silently ignored, so that the returned samples could include excluded responses. Samples could also include excluded responses if the restrictions left only one possible response.
* **Failures with restrictions.** Requests that excluded or fixed the number of responses at either end of the scale often stopped with an unrelated error, as did all lists with several `restrictions_minimum` in R 4.3 and later (the latter fixed by Lukas Jung). These errors did not indicate that the statistics were impossible.
* **Lists of possible means.** `GRIM_test(return_values = TRUE)` left out some possible means when there were several.
* **GRIMMER passes with very small SDs.** Some SDs below the smallest value that integer responses can produce passed when no scale limits were provided, for example `GRIMMER_test(mean = 2.4, sd = 0.3, n_obs = 15)`.
* **"Error in calculating range of possible standard deviations".** `GRIMMER_test()` with scale limits and `set_parameters()` stopped with this error for some possible statistics, particularly on multi-item scales. They now return a result. SD limits are also correct for means at or very near the scale limits (thanks to Ian Hussey).

## New features

* `boundary_test()` checks whether an SD falls within the bounds for the mean, sample size and scale limits. Values inside the bounds can still be impossible. This was previously only available as part of `GRIMMER_test()`.
* `GRIM_test()` accepts `min_val` and `max_val`, so that means outside the scale fail (#2).
* `GRIM_test()` and `GRIMMER_test()` can return a list with the verdict and the compatible values (`return_list = TRUE`), and `GRIMMER_test()` can return the compatible SDs (`return_values = TRUE`). Warnings can be suppressed with `quiet = TRUE`.
* The warning that a sample is too large for the GRIM test now refers to the number of observations multiplied by the number of items, and also appears when that product is exactly at the limit, for example 100 observations with two decimal places (#1).

## Changes that can affect existing code

* **Means that end in zero now need `m_prec`.** R drops trailing zeros, so that 3.40 is treated as 3.4. Version 0.2.1 tested only the exact mean closest to 3.4 and therefore usually still gave the verdict for 3.40. `GRIMMER_test()` and `set_parameters()` now consider all means that round to 3.4, so that many more impossible SDs pass unless `m_prec = 2` is set. `GRIMMER_test()` warns about this when the sample size times the number of items is at least 10 to the power of the inferred precision. `set_parameters()` does not warn.
* The same `seed` leads to different samples than in version 0.2.1. Setting a `seed` no longer changes the state of the random number generator outside the function.
* Halfway values are accepted whichever way they were rounded, both when testing statistics and when searching for samples.
* `iterations` counts the adjustments made to the SD, so it is 0 if the first candidate fits. Failed searches return the closest sample found, with its own mean and SD.
* If two possible means are equally close to a mean that fails the GRIM test, `GRIM_test(return_values = TRUE)` returns both.
* `dont_test = TRUE` in `set_parameters()` now skips all tests of the statistics, including the SD limits.
* Invalid inputs now lead to clear errors. This includes statistics with more decimal places than the specified precision, scale limits that are not integers, only one of `min_val` and `max_val`, restriction names that do not identify a single response, and more restricted responses than observations.

## Interpretation

* The documentation now states what the tests can show. Passing GRIMMER does not prove that a sample with the reported statistics exists, and a failed SPRITE search does not prove that none exists. This applies especially to requests that fix the frequencies of several responses, where the search can miss existing solutions.

# rsprite2 0.2.1

* `GRIMMER_test()` now supports multi-item scales, as Aurélien Allard kindly extended his algorithm

# rsprite2 0.2.0

* Added GRIMMER test (`GRIMMER_test()`) to catch impossible standard deviations, using the [algorithm developed by Aurélien Allard](https://aurelienallard.netlify.app/post/anaytic-grimmer-possibility-standard-deviations/)

# rsprite2 0.1.0

* Ported SPRITE algorithm from [rSPRITE](https://github.com/sTeamTraen/rSPRITE) 0.17 by Nick Brown
* Added support for multi-scale responses, inspired by [pySPRITE](https://github.com/QuentinAndre/pysprite)
* Added support for more complex restrictions, including minimum frequencies
* First submission to CRAN

# rsprite2 0.0.0 Known limitations / tasks for future development

* `set_parameters` does not consider the restrictions provided when running the GRIM test. Doing so would help to catch some impossible restrictions at this stage.
