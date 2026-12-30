
## I-527 - the run used settings the Check screen did not show (found 30 Dec on build-114, fixed)
B06 on build-114: the Check screen stated the joint set was clumped at r2 < 0.01 within 10,000 kb and counted 133 instruments.
The run then used 104, the count that the fixed default of r2 0.001 gives, and said so only in one line of the activity log.
Cause: the Check screen reads the settings with check_opts_for, which falls back to the clumping of the exposures when the study
has none of its own (the I-526 fix); the run queue read them with check_opts_get, which has no fallback. The I-526 fix reached
the screen and not the run, so the screen became a more convincing way to be wrong than the silence it replaced.
Two faults, both fixed:
1. app.R queued the run with check_opts_get, which has no fallback, while the Check screen reads check_opts_for, which has one.
   The queue now calls check_opts_for(rv$h, a).
2. The deeper one: check_opts_for finds the exposures through study_mv_ex, which read only the study's "design". A run writes the
   design AFTER it has asked for these settings, so on a first run there was no design and the exposures could not be found, and
   the joint clumping fell back to the fixed 0.001 even with the first fault repaired. The Check step escaped this only because it
   passes its exposures with the action. study_mv_ex now reads the saved "pairs" as well, which exist from the Data step onward.
The library recipes did record the clumping (r2 0.01, 10,000 kb) all along, so the app's words "the exposures do not record the
clumping they were prepared with" were wrong, not the data. Two tests cover the pair.
Until the build with this fix is installed, every multivariable study must have its Check options opened and saved by hand
before the run, which writes check_opts and makes both paths agree.
