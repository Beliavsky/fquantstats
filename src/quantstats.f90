!> fquantstats: a translation of quantstats (https://github.com/ranaroussi/quantstats,
!> Copyright (c) Ran Aroussi, Apache License 2.0) to Fortran. `use quantstats` gives
!> access to everything.
module quantstats
use qs_utils
use qs_stats
use qs_reports
use qs_montecarlo
implicit none
public
end module quantstats
