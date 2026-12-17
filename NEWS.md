# wcep (development version 1.0.3.9003)
## Major changes
* Addition of log-rank type test for output when split = TRUE
* Add utility function for group splitting
* Allow plotting of unequal follow-up times
* Add additional efficiency updates and error checks to plot code

## Minor updates
* New error logging when multiple events per ID/time interval occur
* New error logging when post-terminal or post-censor events occur in data

# wcep (development version 1.0.3.9002)
## Major changes
* Full rewrite of data processing core code to use data.table functionality.
  - Processing speeds cut by ~50-80%.
  - Ability to handle slightly larger data before memory limit reached.
* Avoids slower use of tidyr and dplyr. 
* Retire nam() function (same functionality now handled internally).
* Rewrite of error handling to better report user input errors.

# wcep (development version 1.0.3.9001)
## Major changes
* Fixed covariance estimation.
* Added simplified survival and variance estimates (group event weighted).
* Improved efficiency of all C++ functions.
* Added capabilities to plot using simplified estimates.
* Updated plot code to allow choice of color scheme.

# wcep (development version 1.0.3.9000)
## Major updates and breaking changes
* Adding ability to handle censoring.
* Update to survival and variance estimators to run in C++.
* Addition of C++ dependencies and removal of progress bar dependencies.
* New progress bar for each estimate component (survival, variance) directly in C++
* Update to R dependency (>= 4.1) to allow for use of pipe `|>`.
* Removal of global Wilcoxon and t-tests.


# wcep 1.0.3

## Minor improvements and fixes

* Adding missing package anchors and bug reporting url.

# wcep 1.0.2

## Minor improvements and fixes

* Fixed incorrect coding for sum of squared survival estimates in variance estimator.
* Updated methods reference in description file.

# wcep 1.0.1

## Minor improvements and fixes

* Update to `left_join()` to remove `stringsAsFactors` argument to comply with 
  with dplyr 1.1.0 (@DavisVaughan).

## Comments
* References updated/added. Variance estimator reference now available in `wcep()` help file.
* Package help file added with instructions for reporting bugs/issues.
* Licence updated to reflect copyright of all package contributors.

# wcep 1.0.0

* Added a `NEWS.md` file to track changes to the package.

## Comments
This is the first version of this package. There is no news.
