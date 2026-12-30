
## I-527 - the run used settings the Check screen did not show (found 30 Dec on build-114, fixed)
B06 on build-114: the Check screen stated the joint set was clumped at r2 < 0.01 within 10,000 kb and counted 133 instruments.
The run then used 104, the count that the fixed default of r2 0.001 gives, and said so only in one line of the activity log.
Cause: the Check screen reads the settings with check_opts_for, which falls back to the clumping of the exposures when the study
has none of its own (the I-526 fix); the run queue read them with check_opts_get, which has no fallback. The I-526 fix reached
the screen and not the run, so the screen became a more convincing way to be wrong than the silence it replaced.
Fixed in app.R: the queue now calls check_opts_for(rv$h, a), the same function. A test pins the two together.
Until the build with this fix is installed, every multivariable study must have its Check options opened and saved by hand
before the run, which writes check_opts and makes both paths agree.
