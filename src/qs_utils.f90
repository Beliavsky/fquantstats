!> Utilities of fquantstats, a translation of quantstats (Copyright (c) Ran Aroussi,
!> Apache License 2.0): preparing returns from prices, excess returns, prices from
!> returns, aggregation by period, benchmarks, quantiles and the normal distribution.
!>
!> A series is fffn's tseries (dates as days since 1970-01-01, values).
module qs_utils
use ffn, only: dp, tseries, nan, is_nan, is_finite, date_to_ymd, ymd_to_date, weekday, ffn_error
implicit none
private
public :: dp, tseries, nan, is_nan, is_finite, qs_error, prepare_returns, to_excess_returns, &
   to_prices, looks_like_returns, prepare_prices, aggregate_returns, group_keys, comp, &
   compsum, quantile, nan_mean, nan_std, nan_sum, nan_count, norm_cdf, norm_pdf, norm_ppf, &
   prepare_benchmark, match_dates, count_consecutive, period_daily, period_monthly, &
   period_quarterly, period_yearly, period_month_of_year, period_quarter_of_year, &
   period_weekly, period_week_of_year, log_returns, make_portfolio, series, pos_inf, &
   yyyy_mm_dd, month_name

integer, parameter :: period_daily = 0, period_monthly = 1, period_quarterly = 2, &
   period_yearly = 3, period_month_of_year = 4, period_quarter_of_year = 5, period_weekly = 6, &
   period_week_of_year = 7

contains

subroutine qs_error(msg)
character(len=*), intent(in) :: msg
call ffn_error(msg)
end subroutine qs_error

real(kind=dp) function pos_inf()
pos_inf = huge(1.0_dp)
pos_inf = pos_inf*2
end function pos_inf

!> a series of dates and values
function series(dates, values) result(s)
integer, intent(in) :: dates(:)
real(kind=dp), intent(in) :: values(:)
type(tseries) :: s
s%dates = dates
s%values = values
end function series

!> yyyy-mm-dd
function yyyy_mm_dd(d) result(s)
use ffn, only: date_str
integer, intent(in) :: d
character(len=10) :: s
s = date_str(d)
end function yyyy_mm_dd

function month_name(m) result(s)
integer, intent(in) :: m
character(len=3) :: s
character(len=3), parameter :: names(12) = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', &
   'Aug', 'Sep', 'Oct', 'Nov', 'Dec']
s = names(m)
end function month_name

!> the mean of the non-NaN values (NaN if none)
real(kind=dp) function nan_mean(x)
real(kind=dp), intent(in) :: x(:)
integer :: n
n = count(.not. is_nan(x))
if (n == 0) then
   nan_mean = nan()
else
   nan_mean = sum(x, mask=.not. is_nan(x))/n
end if
end function nan_mean

!> the standard deviation of the non-NaN values with ddof (1 by default, as pandas)
real(kind=dp) function nan_std(x, ddof)
real(kind=dp), intent(in) :: x(:)
integer, intent(in), optional :: ddof
integer :: n, d
real(kind=dp) :: m
d = 1
if (present(ddof)) d = ddof
n = count(.not. is_nan(x))
if (n - d <= 0) then
   nan_std = nan()
   return
end if
m = sum(x, mask=.not. is_nan(x))/n
nan_std = sqrt(sum((x - m)**2, mask=.not. is_nan(x))/(n - d))
end function nan_std

real(kind=dp) function nan_sum(x)
real(kind=dp), intent(in) :: x(:)
nan_sum = sum(x, mask=.not. is_nan(x))
end function nan_sum

integer function nan_count(x)
real(kind=dp), intent(in) :: x(:)
nan_count = count(.not. is_nan(x))
end function nan_count

!> pandas quantile (linear interpolation) of the non-NaN values
real(kind=dp) function quantile(x, q) result(v)
real(kind=dp), intent(in) :: x(:), q
real(kind=dp), allocatable :: s(:)
real(kind=dp) :: h, t
integer :: i, j, lo
s = pack(x, .not. is_nan(x))
if (size(s) == 0) then
   v = nan()
   return
end if
do i = 2, size(s)
   t = s(i)
   j = i - 1
   do while (j >= 1)
      if (s(j) <= t) exit
      s(j + 1) = s(j)
      j = j - 1
   end do
   s(j + 1) = t
end do
h = (size(s) - 1)*q
lo = floor(h)
if (lo >= size(s) - 1) then
   v = s(size(s))
else
   v = s(lo + 1) + (h - lo)*(s(lo + 2) - s(lo + 1))
end if
end function quantile

!> the product of (1 + r) minus 1, ignoring NaN (quantstats' comp)
real(kind=dp) function comp(r)
real(kind=dp), intent(in) :: r(:)
integer :: i
comp = 1
do i = 1, size(r)
   if (.not. is_nan(r(i))) comp = comp*(1 + r(i))
end do
comp = comp - 1
end function comp

!> cumulative compounded returns, NaN as 0 (compsum)
function compsum(r) result(c)
real(kind=dp), intent(in) :: r(:)
real(kind=dp) :: c(size(r))
real(kind=dp) :: p
integer :: i
p = 1
do i = 1, size(r)
   if (.not. is_nan(r(i))) p = p*(1 + r(i))
   c(i) = p - 1
end do
end function compsum

!> returns from prices (when all values are >= 0 and some above 1, as quantstats
!> guesses), infinities as NaN, less the risk-free rate rf (per year, converted to
!> per period with nperiods; per period if nperiods is absent)
function prepare_returns(s, rf, nperiods, apply_rf) result(r)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: rf
integer, intent(in), optional :: nperiods
logical, intent(in), optional :: apply_rf
type(tseries) :: r
real(kind=dp), allocatable :: v(:)
logical :: app
integer :: i
r%dates = s%dates
v = s%values
if (nan_count(v) > 0) then
   if (minval(v, mask=.not. is_nan(v)) >= 0 .and. maxval(v, mask=.not. is_nan(v)) > 1) then
      r%values = v
      r%values(1) = nan()
      do i = 2, size(v)
         r%values(i) = v(i)/v(i - 1) - 1
      end do
      v = r%values
   end if
end if
where (.not. is_finite(v) .and. .not. is_nan(v)) v = nan()
r%values = v
app = .true.
if (present(apply_rf)) app = apply_rf
if (app .and. present(rf)) then
   if (rf > 0) r = to_excess_returns(r, rf, nperiods)
end if
end function prepare_returns

!> returns less the risk-free rate (annual rf deannualized with nperiods if given)
function to_excess_returns(s, rf, nperiods) result(r)
type(tseries), intent(in) :: s
real(kind=dp), intent(in) :: rf
integer, intent(in), optional :: nperiods
type(tseries) :: r
real(kind=dp) :: rate
rate = rf
if (present(nperiods)) rate = (1 + rf)**(1.0_dp/nperiods) - 1
r%dates = s%dates
r%values = s%values - rate
end function to_excess_returns

!> log returns (of the prepared returns)
function log_returns(s, rf, nperiods) result(r)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: rf
integer, intent(in), optional :: nperiods
type(tseries) :: r
r = prepare_returns(s, rf, nperiods)
r%values = log(r%values + 1)
where (.not. is_finite(r%values)) r%values = nan()
end function log_returns

!> prices from returns, starting from base (NaN returns as 0)
function to_prices(s, base) result(p)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: base
type(tseries) :: p
real(kind=dp) :: b
real(kind=dp), allocatable :: v(:)
b = 100000.0_dp
if (present(base)) b = base
v = s%values
where (is_nan(v)) v = 0
p%dates = s%dates
p%values = b + b*compsum(v)
end function to_prices

!> a balance from returns: 'comp' (compounded), 'sum' or 'rev'
function make_portfolio(s, start_balance, mode) result(p)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: start_balance
character(len=*), intent(in), optional :: mode
type(tseries) :: p
type(tseries) :: r
real(kind=dp) :: b, c, prev
character(len=:), allocatable :: md
integer :: i, n
b = 100000.0_dp
if (present(start_balance)) b = start_balance
md = 'comp'
if (present(mode)) md = mode
r = prepare_returns(s)
n = size(r%values)
allocate (p%dates(n + 1), p%values(n + 1))
p%dates(1) = r%dates(1) - 1
p%dates(2:) = r%dates
p%values(1) = b
select case (md)
case ('sum', 'cumsum')
   c = 0
   do i = 1, n
      if (.not. is_nan(r%values(i))) c = c + r%values(i)
      p%values(i + 1) = b + b*c
   end do
case ('comp', 'compsum')
   p%values(2:) = b + b*compsum(r%values)
case default
   c = 0
   prev = b
   do i = 1, n
      if (i > 1) prev = b + b*r%values(i - 1)
      if (is_nan(prev)) prev = b
      c = c + prev*r%values(i)
      p%values(i + 1) = b + c
   end do
end select
end function make_portfolio

!> whether values look like returns rather than prices
logical function looks_like_returns(v)
real(kind=dp), intent(in) :: v(:)
looks_like_returns = minval(v, mask=.not. is_nan(v)) < 0 .or. maxval(v, mask=.not. is_nan(v)) < 1
end function looks_like_returns

!> prices (from returns with base 1 if the values look like returns), NaN filled
!> forward then backward
function prepare_prices(s) result(p)
type(tseries), intent(in) :: s
type(tseries) :: p
integer :: i
if (looks_like_returns(s%values)) then
   p = to_prices(s, 1.0_dp)
else
   p = s
end if
where (.not. is_finite(p%values)) p%values = nan()
do i = 2, size(p%values)
   if (is_nan(p%values(i))) p%values(i) = p%values(i - 1)
end do
do i = size(p%values) - 1, 1, -1
   if (is_nan(p%values(i))) p%values(i) = p%values(i + 1)
end do
end function prepare_prices

!> ISO year * 100 + ISO week
integer function iso_week_key(d) result(k)
integer, intent(in) :: d
integer :: thursday, y, m, dd
thursday = d - weekday(d) + 3
call date_to_ymd(thursday, y, m, dd)
k = y*100 + (thursday - ymd_to_date(y, 1, 1))/7 + 1
end function iso_week_key

!> the group of each date for a period (period_*)
function group_keys(dates, period) result(k)
integer, intent(in) :: dates(:), period
integer :: k(size(dates))
integer :: i, y, m, d
do i = 1, size(dates)
   call date_to_ymd(dates(i), y, m, d)
   select case (period)
   case (period_monthly); k(i) = y*100 + m
   case (period_quarterly); k(i) = y*10 + (m - 1)/3 + 1
   case (period_yearly); k(i) = y
   case (period_month_of_year); k(i) = m
   case (period_quarter_of_year); k(i) = (m - 1)/3 + 1
   case (period_weekly); k(i) = iso_week_key(dates(i))
   case (period_week_of_year); k(i) = mod(iso_week_key(dates(i)), 100)
   case default; k(i) = dates(i)
   end select
end do
end function group_keys

!> returns aggregated by period (compounded, or summed), one value per group in
!> ascending order of the group (quantstats' aggregate_returns); keys are the groups
subroutine aggregate_returns(s, period, values, keys, compounded)
type(tseries), intent(in) :: s
integer, intent(in) :: period
real(kind=dp), allocatable, intent(out) :: values(:)
integer, allocatable, intent(out), optional :: keys(:)
logical, intent(in), optional :: compounded
integer, allocatable :: k(:), uk(:)
logical :: cmp
integer :: i, j, n
cmp = .true.
if (present(compounded)) cmp = compounded
if (period == period_daily) then
   values = s%values
   if (present(keys)) keys = s%dates
   return
end if
k = group_keys(s%dates, period)
uk = unique_sorted(k)
n = size(uk)
allocate (values(n))
do j = 1, n
   if (cmp) then
      values(j) = comp(pack(s%values, k == uk(j)))
   else
      values(j) = nan_sum(pack(s%values, k == uk(j)))
   end if
end do
if (present(keys)) keys = uk
if (.false.) i = 0
end subroutine aggregate_returns

function unique_sorted(k) result(u)
integer, intent(in) :: k(:)
integer, allocatable :: u(:)
integer :: i, j, t
integer, allocatable :: s(:)
s = k
do i = 2, size(s)
   t = s(i)
   j = i - 1
   do while (j >= 1)
      if (s(j) <= t) exit
      s(j + 1) = s(j)
      j = j - 1
   end do
   s(j + 1) = t
end do
allocate (u(0))
do i = 1, size(s)
   if (i == 1) then
      u = [u, s(i)]
   else if (s(i) /= s(i - 1)) then
      u = [u, s(i)]
   end if
end do
end function unique_sorted

!> the length of the run of true values ending at each position (0 where false)
function count_consecutive(b) result(c)
logical, intent(in) :: b(:)
integer :: c(size(b))
integer :: i
do i = 1, size(b)
   if (.not. b(i)) then
      c(i) = 0
   else if (i == 1) then
      c(i) = 1
   else
      c(i) = c(i - 1) + 1
   end if
end do
end function count_consecutive

!> the benchmark as returns on the dates of the strategy (quantstats'
!> _prepare_benchmark): if its dates differ, its prices are taken on the first of
!> its dates on or after each strategy date
function prepare_benchmark(b, dates) result(r)
type(tseries), intent(in) :: b
integer, intent(in) :: dates(:)
type(tseries) :: r
type(tseries) :: p, bb
real(kind=dp), allocatable :: v(:)
integer :: i, j
logical :: same
! unlike quantstats, prices are converted and NaN dropped before the dates are
! compared, so a leading NaN return (of pct_change) costs no day
p = prepare_returns(b, apply_rf=.false.)
bb%dates = pack(p%dates, .not. is_nan(p%values))
bb%values = pack(p%values, .not. is_nan(p%values))
same = size(bb%dates) == size(dates)
if (same) same = all(bb%dates == dates)
if (.not. same) then
   p = to_prices(bb, 1.0_dp)
   allocate (v(size(dates)))
   j = 1
   do i = 1, size(dates)
      do while (j <= size(p%dates))
         if (p%dates(j) >= dates(i)) exit
         j = j + 1
      end do
      if (j <= size(p%dates) .and. dates(i) <= dates(size(dates))) then
         v(i) = p%values(j)
      else
         v(i) = nan()
      end if
   end do
   bb%dates = dates
   deallocate (bb%values)
   allocate (bb%values(size(dates)))
   bb%values(1) = 0
   do i = 2, size(dates)
      bb%values(i) = v(i)/v(i - 1) - 1
      if (is_nan(bb%values(i))) bb%values(i) = 0
   end do
end if
r = prepare_returns(bb, apply_rf=.false.)
end function prepare_benchmark

!> both series from the later of their first nonzero returns
subroutine match_dates(r, b)
type(tseries), intent(inout) :: r, b
integer :: lr, lb, loc
lr = first_nonzero(r)
lb = first_nonzero(b)
loc = max(lr, lb)
r = after(r, loc)
b = after(b, loc)
contains
integer function first_nonzero(s) result(d)
type(tseries), intent(in) :: s
integer :: i
d = s%dates(1)
do i = 1, size(s%values)
   if (s%values(i) /= 0) then
      d = s%dates(i)
      return
   end if
end do
end function first_nonzero
function after(s, d) result(t)
type(tseries), intent(in) :: s
integer, intent(in) :: d
type(tseries) :: t
t%dates = pack(s%dates, s%dates >= d)
t%values = pack(s%values, s%dates >= d)
end function after
end subroutine match_dates

real(kind=dp) function norm_cdf(x)
real(kind=dp), intent(in) :: x
norm_cdf = 0.5_dp*erfc(-x/sqrt(2.0_dp))
end function norm_cdf

real(kind=dp) function norm_pdf(x)
real(kind=dp), intent(in) :: x
norm_pdf = exp(-x*x/2)/sqrt(2*acos(-1.0_dp))
end function norm_pdf

!> the inverse of the standard normal distribution (Acklam's approximation with
!> two Newton steps), scaled to mean mu and standard deviation sigma
real(kind=dp) function norm_ppf(p, mu, sigma) result(x)
real(kind=dp), intent(in) :: p
real(kind=dp), intent(in), optional :: mu, sigma
real(kind=dp), parameter :: a(6) = [-3.969683028665376e+01_dp, 2.209460984245205e+02_dp, &
   -2.759285104469687e+02_dp, 1.383577518672690e+02_dp, -3.066479806614716e+01_dp, &
   2.506628277459239e+00_dp]
real(kind=dp), parameter :: b(5) = [-5.447609879822406e+01_dp, 1.615858368580409e+02_dp, &
   -1.556989798598866e+02_dp, 6.680131188771972e+01_dp, -1.328068155288572e+01_dp]
real(kind=dp), parameter :: c(6) = [-7.784894002430293e-03_dp, -3.223964580411365e-01_dp, &
   -2.400758277161838e+00_dp, -2.549732539343734e+00_dp, 4.374664141464968e+00_dp, &
   2.938163982698783e+00_dp]
real(kind=dp), parameter :: d(4) = [7.784695709041462e-03_dp, 3.224671290700398e-01_dp, &
   2.445134137142996e+00_dp, 3.754408661907416e+00_dp]
real(kind=dp) :: q, r, e, u
integer :: k
if (is_nan(p) .or. p < 0 .or. p > 1) then
   x = nan()
   return
else if (p == 0) then
   x = -pos_inf()
   return
else if (p == 1) then
   x = pos_inf()
   return
end if
if (p < 0.02425_dp) then
   q = sqrt(-2*log(p))
   x = (((((c(1)*q + c(2))*q + c(3))*q + c(4))*q + c(5))*q + c(6))/ &
      ((((d(1)*q + d(2))*q + d(3))*q + d(4))*q + 1)
else if (p <= 1 - 0.02425_dp) then
   q = p - 0.5_dp
   r = q*q
   x = (((((a(1)*r + a(2))*r + a(3))*r + a(4))*r + a(5))*r + a(6))*q/ &
      (((((b(1)*r + b(2))*r + b(3))*r + b(4))*r + b(5))*r + 1)
else
   q = sqrt(-2*log(1 - p))
   x = -(((((c(1)*q + c(2))*q + c(3))*q + c(4))*q + c(5))*q + c(6))/ &
      ((((d(1)*q + d(2))*q + d(3))*q + d(4))*q + 1)
end if
do k = 1, 2
   e = norm_cdf(x) - p
   u = e*sqrt(2*acos(-1.0_dp))*exp(x*x/2)
   x = x - u/(1 + x*u/2)
end do
if (present(sigma)) x = x*sigma
if (present(mu)) x = x + mu
end function norm_ppf

end module qs_utils
