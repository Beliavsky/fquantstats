!> Performance and risk metrics of quantstats (quantstats.stats). Functions take a
!> series of returns (prices are converted, as quantstats does) and follow
!> quantstats' conventions: pandas standard deviations (ddof 1), 252 periods a year
!> by default, rf an annual risk-free rate.
module qs_stats
use qs_utils
use ffn, only: nan_skew, nan_kurt, date_to_ymd
implicit none
private
public :: comp_s, expected_return, best, worst, consecutive_wins, consecutive_losses, exposure, &
   win_rate, avg_return, avg_win, avg_loss, volatility, rolling_volatility, autocorr_penalty, &
   sharpe, smart_sharpe, rolling_sharpe, sortino, smart_sortino, rolling_sortino, &
   adjusted_sortino, probabilistic_ratio, probabilistic_sharpe_ratio, &
   probabilistic_sortino_ratio, probabilistic_adjusted_sortino_ratio, treynor_ratio, omega, &
   gain_to_pain_ratio, cagr, rar, skew, kurtosis, calmar, ulcer_index, ulcer_performance_index, &
   serenity_index, risk_of_ruin, value_at_risk, conditional_value_at_risk, tail_ratio, &
   payoff_ratio, profit_ratio, profit_factor, cpc_index, common_sense_ratio, outlier_win_ratio, &
   outlier_loss_ratio, recovery_factor, risk_return_ratio, max_drawdown, to_drawdown_series, &
   kelly_criterion, r_squared, information_ratio, greeks, rolling_greeks, monthly_returns, &
   compare_eoy, drawdown_details, drawdown_info, implied_volatility, pct_rank, &
   outliers, remove_outliers

!> drawdown episodes (quantstats' drawdown_details)
type, public :: drawdown_info
   integer, allocatable :: start(:), valley(:), end(:), days(:)
   real(kind=dp), allocatable :: max_drawdown(:), max_drawdown_99(:)   !< percent
end type drawdown_info

contains

!> total compounded return
real(kind=dp) function comp_s(r)
type(tseries), intent(in) :: r
comp_s = comp(r%values)
end function comp_s

!> the geometric mean return of the (aggregated) returns
real(kind=dp) function expected_return(s, period, compounded) result(v)
type(tseries), intent(in) :: s
integer, intent(in), optional :: period
logical, intent(in), optional :: compounded
real(kind=dp), allocatable :: a(:)
type(tseries) :: r
real(kind=dp) :: p
integer :: i
r = prepare_returns(s)
call aggregate_returns(r, opt_period(period), a, compounded=compounded)
p = 1
do i = 1, size(a)
   if (.not. is_nan(a(i))) p = p*(1 + a(i))
end do
v = p**(1.0_dp/nan_count(a)) - 1
end function expected_return

integer function opt_period(period)
integer, intent(in), optional :: period
opt_period = period_daily
if (present(period)) opt_period = period
end function opt_period

function aggregated(s, period, compounded) result(a)
type(tseries), intent(in) :: s
integer, intent(in), optional :: period
logical, intent(in), optional :: compounded
real(kind=dp), allocatable :: a(:)
call aggregate_returns(prepare_returns(s), opt_period(period), a, compounded=compounded)
end function aggregated

real(kind=dp) function best(s, period, compounded)
type(tseries), intent(in) :: s
integer, intent(in), optional :: period
logical, intent(in), optional :: compounded
real(kind=dp), allocatable :: a(:)
a = aggregated(s, period, compounded)
best = maxval(a, mask=.not. is_nan(a))
end function best

real(kind=dp) function worst(s, period, compounded)
type(tseries), intent(in) :: s
integer, intent(in), optional :: period
logical, intent(in), optional :: compounded
real(kind=dp), allocatable :: a(:)
a = aggregated(s, period, compounded)
worst = minval(a, mask=.not. is_nan(a))
end function worst

integer function consecutive_wins(s, period, compounded)
type(tseries), intent(in) :: s
integer, intent(in), optional :: period
logical, intent(in), optional :: compounded
consecutive_wins = maxval(count_consecutive(aggregated(s, period, compounded) > 0))
end function consecutive_wins

integer function consecutive_losses(s, period, compounded)
type(tseries), intent(in) :: s
integer, intent(in), optional :: period
logical, intent(in), optional :: compounded
consecutive_losses = maxval(count_consecutive(aggregated(s, period, compounded) < 0))
end function consecutive_losses

!> the fraction of nonzero returns (time in market), rounded up to 0.01
real(kind=dp) function exposure(s)
type(tseries), intent(in) :: s
type(tseries) :: r
integer :: observed
r = prepare_returns(s)
observed = nan_count(r%values)
if (observed == 0) then
   exposure = 0
   return
end if
exposure = real(count(.not. is_nan(r%values) .and. r%values /= 0), dp)/observed
exposure = ceiling(exposure*100)/100.0_dp
end function exposure

!> the fraction of positive among the nonzero (aggregated) returns
real(kind=dp) function win_rate(s, period, compounded)
type(tseries), intent(in) :: s
integer, intent(in), optional :: period
logical, intent(in), optional :: compounded
real(kind=dp), allocatable :: a(:)
a = aggregated(s, period, compounded)
a = pack(a, .not. is_nan(a))
if (count(a /= 0) == 0) then
   win_rate = 0
else
   win_rate = real(count(a > 0), dp)/count(a /= 0)
end if
end function win_rate

real(kind=dp) function avg_return(s, period, compounded)
type(tseries), intent(in) :: s
integer, intent(in), optional :: period
logical, intent(in), optional :: compounded
real(kind=dp), allocatable :: a(:)
a = aggregated(s, period, compounded)
avg_return = nan_mean(pack(a, a /= 0))
end function avg_return

real(kind=dp) function avg_win(s, period, compounded)
type(tseries), intent(in) :: s
integer, intent(in), optional :: period
logical, intent(in), optional :: compounded
real(kind=dp), allocatable :: a(:)
a = aggregated(s, period, compounded)
avg_win = nan_mean(pack(a, a > 0))
end function avg_win

real(kind=dp) function avg_loss(s, period, compounded)
type(tseries), intent(in) :: s
integer, intent(in), optional :: period
logical, intent(in), optional :: compounded
real(kind=dp), allocatable :: a(:)
a = aggregated(s, period, compounded)
avg_loss = nan_mean(pack(a, a < 0))
end function avg_loss

!> standard deviation, annualized with sqrt(periods) (252) unless annualize is false
real(kind=dp) function volatility(s, periods, annualize)
type(tseries), intent(in) :: s
integer, intent(in), optional :: periods
logical, intent(in), optional :: annualize
type(tseries) :: r
r = prepare_returns(s)
volatility = nan_std(r%values)
if (opt_l(annualize, .true.)) volatility = volatility*sqrt(real(opt_i(periods, 252), dp))
end function volatility

integer function opt_i(x, d)
integer, intent(in), optional :: x
integer, intent(in) :: d
opt_i = d
if (present(x)) opt_i = x
end function opt_i

logical function opt_l(x, d)
logical, intent(in), optional :: x
logical, intent(in) :: d
opt_l = d
if (present(x)) opt_l = x
end function opt_l

real(kind=dp) function opt_r(x, d)
real(kind=dp), intent(in), optional :: x
real(kind=dp), intent(in) :: d
opt_r = d
if (present(x)) opt_r = x
end function opt_r

!> rolling standard deviation over window rows (NaN until full), annualized
function rolling_std(v, window) result(out)
real(kind=dp), intent(in) :: v(:)
integer, intent(in) :: window
real(kind=dp) :: out(size(v))
integer :: i
out = nan()
do i = window, size(v)
   if (any(is_nan(v(i - window + 1:i)))) cycle
   out(i) = nan_std(v(i - window + 1:i))
end do
end function rolling_std

function rolling_mean(v, window) result(out)
real(kind=dp), intent(in) :: v(:)
integer, intent(in) :: window
real(kind=dp) :: out(size(v))
integer :: i
out = nan()
do i = window, size(v)
   if (any(is_nan(v(i - window + 1:i)))) cycle
   out(i) = sum(v(i - window + 1:i))/window
end do
end function rolling_mean

!> rolling volatility over rolling_period (126) rows, annualized with periods_per_year
function rolling_volatility(s, rolling_period, periods_per_year) result(out)
type(tseries), intent(in) :: s
integer, intent(in), optional :: rolling_period, periods_per_year
type(tseries) :: out
type(tseries) :: r
r = prepare_returns(s)
out%dates = r%dates
out%values = rolling_std(r%values, opt_i(rolling_period, 126))*sqrt(real(opt_i(periods_per_year, 252), dp))
end function rolling_volatility

!> rolling volatility of log returns over periods rows
function implied_volatility(s, periods) result(out)
type(tseries), intent(in) :: s
integer, intent(in), optional :: periods
type(tseries) :: out
type(tseries) :: l
integer :: p
p = opt_i(periods, 252)
l = log_returns(s)
out%dates = l%dates
out%values = rolling_std(l%values, p)*sqrt(real(p, dp))
end function implied_volatility

!> the penalty for autocorrelation of returns (smart Sharpe and Sortino)
real(kind=dp) function autocorr_penalty(s) result(p)
type(tseries), intent(in) :: s
real(kind=dp), allocatable :: v(:), x(:), y(:)
real(kind=dp) :: coef, mx, my
integer :: n, k
v = pack(s%values, .not. is_nan(s%values))
n = size(v)
if (n < 2) then
   p = 1
   return
end if
x = v(1:n - 1)
y = v(2:n)
mx = sum(x)/size(x)
my = sum(y)/size(y)
coef = abs(sum((x - mx)*(y - my))/sqrt(sum((x - mx)**2)*sum((y - my)**2)))
if (is_nan(coef)) then
   p = 1
   return
end if
p = 0
do k = 1, n - 1
   p = p + real(n - k, dp)/n*coef**k
end do
p = sqrt(1 + 2*p)
end function autocorr_penalty

!> the Sharpe ratio: mean excess return over its standard deviation (times the
!> autocorrelation penalty with smart), annualized with sqrt(periods)
real(kind=dp) function sharpe(s, rf, periods, annualize, smart)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: rf
integer, intent(in), optional :: periods
logical, intent(in), optional :: annualize, smart
type(tseries) :: r
real(kind=dp) :: divisor
integer :: p
p = opt_i(periods, 252)
r = prepare_returns(s, opt_r(rf, 0.0_dp), p)
divisor = nan_std(r%values)
if (opt_l(smart, .false.)) divisor = divisor*autocorr_penalty(r)
sharpe = nan_mean(r%values)/divisor
if (opt_l(annualize, .true.)) sharpe = sharpe*sqrt(real(p, dp))
end function sharpe

real(kind=dp) function smart_sharpe(s, rf, periods, annualize)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: rf
integer, intent(in), optional :: periods
logical, intent(in), optional :: annualize
smart_sharpe = sharpe(s, rf, periods, annualize, .true.)
end function smart_sharpe

!> rolling Sharpe ratio over rolling_period (126) rows
function rolling_sharpe(s, rf, rolling_period, annualize, periods_per_year) result(out)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: rf
integer, intent(in), optional :: rolling_period, periods_per_year
logical, intent(in), optional :: annualize
type(tseries) :: out
type(tseries) :: r
integer :: w, p
w = opt_i(rolling_period, 126)
p = opt_i(periods_per_year, 252)
r = prepare_returns(s, opt_r(rf, 0.0_dp), p)
out%dates = r%dates
out%values = rolling_mean(r%values, w)/rolling_std(r%values, w)
if (opt_l(annualize, .true.)) out%values = out%values*sqrt(real(p, dp))
end function rolling_sharpe

!> the Sortino ratio: mean excess return over the downside deviation
real(kind=dp) function sortino(s, rf, periods, annualize, smart)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: rf
integer, intent(in), optional :: periods
logical, intent(in), optional :: annualize, smart
type(tseries) :: r
real(kind=dp) :: downside
integer :: p
p = opt_i(periods, 252)
r = prepare_returns(s, opt_r(rf, 0.0_dp), p)
downside = sqrt(sum(r%values**2, mask=r%values < 0)/nan_count(r%values))
if (opt_l(smart, .false.)) downside = downside*autocorr_penalty(r)
if (downside == 0) then
   sortino = nan()
else
   sortino = nan_mean(r%values)/downside
end if
if (opt_l(annualize, .true.)) sortino = sortino*sqrt(real(p, dp))
end function sortino

real(kind=dp) function smart_sortino(s, rf, periods, annualize)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: rf
integer, intent(in), optional :: periods
logical, intent(in), optional :: annualize
smart_sortino = sortino(s, rf, periods, annualize, .true.)
end function smart_sortino

real(kind=dp) function adjusted_sortino(s, rf, periods, annualize, smart)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: rf
integer, intent(in), optional :: periods
logical, intent(in), optional :: annualize, smart
adjusted_sortino = sortino(s, rf, periods, annualize, smart)/sqrt(2.0_dp)
end function adjusted_sortino

!> rolling Sortino ratio over rolling_period (126) rows
function rolling_sortino(s, rf, rolling_period, annualize, periods_per_year) result(out)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: rf
integer, intent(in), optional :: rolling_period, periods_per_year
logical, intent(in), optional :: annualize
type(tseries) :: out
type(tseries) :: r
real(kind=dp), allocatable :: down(:), mean(:)
integer :: w, p, i
w = opt_i(rolling_period, 126)
p = opt_i(periods_per_year, 252)
r = prepare_returns(s, opt_r(rf, 0.0_dp), p)
allocate (down(size(r%values)))
down = nan()
do i = w, size(r%values)
   if (any(is_nan(r%values(i - w + 1:i)))) cycle
   down(i) = sum(r%values(i - w + 1:i)**2, mask=r%values(i - w + 1:i) < 0)/w
end do
mean = rolling_mean(r%values, w)
out%dates = r%dates
out%values = mean/sqrt(down)
if (opt_l(annualize, .true.)) out%values = out%values*sqrt(real(p, dp))
end function rolling_sortino

!> the probabilistic ratio (of the 'sharpe', 'sortino' or 'adjusted_sortino'):
!> the probability that the true ratio exceeds zero
real(kind=dp) function probabilistic_ratio(s, rf, base, periods, smart) result(psr)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: rf
character(len=*), intent(in), optional :: base
integer, intent(in), optional :: periods
logical, intent(in), optional :: smart
real(kind=dp) :: b, sk, ku, sigma
integer :: n
character(len=:), allocatable :: bs
bs = 'sharpe'
if (present(base)) bs = base
select case (bs)
case ('sharpe')
   b = sharpe(s, rf, periods, .false., smart)
case ('sortino')
   b = sortino(s, rf, periods, .false., smart)
case ('adjusted_sortino')
   b = adjusted_sortino(s, rf, periods, .false., smart)
case default
   call qs_error("Invalid metric '"//bs//"'. Must be one of: 'sharpe', 'sortino', or 'adjusted_sortino'")
end select
sk = nan_skew(s%values)
ku = nan_kurt(s%values) + 3
n = size(s%values)
sigma = sqrt((1 - sk*b + (ku - 1)/4*b**2)/(n - 1))
psr = norm_cdf(b/sigma)
end function probabilistic_ratio

real(kind=dp) function probabilistic_sharpe_ratio(s, rf, periods, smart)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: rf
integer, intent(in), optional :: periods
logical, intent(in), optional :: smart
probabilistic_sharpe_ratio = probabilistic_ratio(s, rf, 'sharpe', periods, smart)
end function probabilistic_sharpe_ratio

real(kind=dp) function probabilistic_sortino_ratio(s, rf, periods, smart)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: rf
integer, intent(in), optional :: periods
logical, intent(in), optional :: smart
probabilistic_sortino_ratio = probabilistic_ratio(s, rf, 'sortino', periods, smart)
end function probabilistic_sortino_ratio

real(kind=dp) function probabilistic_adjusted_sortino_ratio(s, rf, periods, smart)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: rf
integer, intent(in), optional :: periods
logical, intent(in), optional :: smart
probabilistic_adjusted_sortino_ratio = probabilistic_ratio(s, rf, 'adjusted_sortino', periods, smart)
end function probabilistic_adjusted_sortino_ratio

!> the returns of s and b on their common dates where both are finite
subroutine paired(s, b, x, y)
type(tseries), intent(in) :: s, b
real(kind=dp), allocatable, intent(out) :: x(:), y(:)
integer :: i, j
allocate (x(0), y(0))
j = 1
do i = 1, size(s%dates)
   do while (j <= size(b%dates))
      if (b%dates(j) >= s%dates(i)) exit
      j = j + 1
   end do
   if (j > size(b%dates)) exit
   if (b%dates(j) /= s%dates(i)) cycle
   if (is_nan(s%values(i)) .or. is_nan(b%values(j))) cycle
   x = [x, s%values(i)]
   y = [y, b%values(j)]
end do
end subroutine paired

!> beta and annualized alpha (times periods) against the benchmark
subroutine greeks(s, benchmark, beta, alpha, periods)
type(tseries), intent(in) :: s, benchmark
real(kind=dp), intent(out) :: beta, alpha
real(kind=dp), intent(in), optional :: periods
type(tseries) :: r, b
real(kind=dp), allocatable :: x(:), y(:)
real(kind=dp) :: mx, my, cxy, vy
r = prepare_returns(s)
b = prepare_benchmark(benchmark, r%dates)
call paired(r, b, x, y)
mx = sum(x)/size(x)
my = sum(y)/size(y)
cxy = sum((x - mx)*(y - my))/(size(x) - 1)
vy = sum((y - my)**2)/(size(y) - 1)
if (vy == 0) then
   beta = nan()
else
   beta = cxy/vy
end if
alpha = (mx - beta*my)*opt_r(periods, 252.0_dp)
if (is_nan(beta)) beta = 0
if (is_nan(alpha)) alpha = 0
end subroutine greeks

!> rolling beta and alpha over periods rows (NaN returns as 0)
subroutine rolling_greeks(s, benchmark, beta, alpha, periods)
type(tseries), intent(in) :: s, benchmark
type(tseries), intent(out) :: beta, alpha
integer, intent(in), optional :: periods
type(tseries) :: r, b
real(kind=dp), allocatable :: x(:), y(:)
real(kind=dp) :: mx, my, sx, sy, cxy
integer :: w, i, n
r = prepare_returns(s)
b = prepare_benchmark(benchmark, r%dates)
w = opt_i(periods, 252)
n = size(r%values)
x = r%values
y = align(b, r%dates)
where (is_nan(x)) x = 0
where (is_nan(y)) y = 0
beta%dates = r%dates
alpha%dates = r%dates
allocate (beta%values(n), alpha%values(n))
beta%values = nan()
alpha%values = nan()
do i = w, n
   associate (xs => x(i - w + 1:i), ys => y(i - w + 1:i))
      mx = sum(xs)/w
      my = sum(ys)/w
      sx = sqrt(sum((xs - mx)**2)/(w - 1))
      sy = sqrt(sum((ys - my)**2)/(w - 1))
      cxy = sum((xs - mx)*(ys - my))/(w - 1)
      if (sy == 0) cycle
      beta%values(i) = cxy/(sx*sy)*sx/sy
      alpha%values(i) = mx - beta%values(i)*my
   end associate
end do
end subroutine rolling_greeks

!> the values of b on the given dates (NaN where missing)
function align(b, dates) result(v)
type(tseries), intent(in) :: b
integer, intent(in) :: dates(:)
real(kind=dp) :: v(size(dates))
integer :: i, j
v = nan()
j = 1
do i = 1, size(dates)
   do while (j <= size(b%dates))
      if (b%dates(j) >= dates(i)) exit
      j = j + 1
   end do
   if (j > size(b%dates)) exit
   if (b%dates(j) == dates(i)) v(i) = b%values(j)
end do
end function align

!> the Treynor ratio: total return less rf over beta
real(kind=dp) function treynor_ratio(s, benchmark, periods, rf)
type(tseries), intent(in) :: s, benchmark
real(kind=dp), intent(in), optional :: periods, rf
real(kind=dp) :: beta, alpha
call greeks(s, benchmark, beta, alpha, periods)
if (beta == 0) then
   treynor_ratio = 0
else
   treynor_ratio = (comp(s%values) - opt_r(rf, 0.0_dp))/beta
end if
end function treynor_ratio

!> the omega ratio: gains over losses relative to the required return
real(kind=dp) function omega(s, rf, required_return, periods)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: rf, required_return
integer, intent(in), optional :: periods
type(tseries) :: r
real(kind=dp) :: rr, threshold, numer, denom
real(kind=dp), allocatable :: x(:)
integer :: p
p = opt_i(periods, 252)
rr = opt_r(required_return, 0.0_dp)
if (size(s%values) < 2 .or. rr <= -1) then
   omega = nan()
   return
end if
r = prepare_returns(s, opt_r(rf, 0.0_dp), p)
if (p == 1) then
   threshold = rr
else
   threshold = (1 + rr)**(1.0_dp/p) - 1
end if
x = r%values - threshold
numer = sum(x, mask=x > 0)
denom = -sum(x, mask=x < 0)
if (denom > 0) then
   omega = numer/denom
else
   omega = nan()
end if
end function omega

!> sum of returns over the sum of losses, of daily (default) or monthly
!> (monthly = .true.) returns
real(kind=dp) function gain_to_pain_ratio(s, monthly)
type(tseries), intent(in) :: s
logical, intent(in), optional :: monthly
type(tseries) :: r
real(kind=dp), allocatable :: a(:)
real(kind=dp) :: down
r = prepare_returns(s, apply_rf=.false.)
if (opt_l(monthly, .false.)) then
   call aggregate_returns(r, period_monthly, a, compounded=.false.)
else
   a = r%values
end if
down = abs(sum(a, mask=a < 0))
if (down == 0) then
   gain_to_pain_ratio = nan()
else
   gain_to_pain_ratio = nan_sum(a)/down
end if
end function gain_to_pain_ratio

!> the compound annual growth rate over count/periods years
real(kind=dp) function cagr(s, rf, compounded, periods)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: rf
logical, intent(in), optional :: compounded
integer, intent(in), optional :: periods
type(tseries) :: r
real(kind=dp) :: total, years, wealth
r = prepare_returns(s, apply_rf=.false.)
if (opt_l(compounded, .true.)) then
   total = comp(r%values)
else
   total = nan_sum(r%values)
end if
years = real(nan_count(s%values), dp)/opt_i(periods, 252)
wealth = total + 1
if (wealth < 0) then
   cagr = nan()
else
   cagr = abs(wealth)**(1/years) - 1
end if
if (.false. .and. present(rf)) cagr = cagr
end function cagr

!> risk-adjusted return: CAGR of the excess returns over the exposure
real(kind=dp) function rar(s, rf, periods, compounded)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: rf
integer, intent(in), optional :: periods
logical, intent(in), optional :: compounded
type(tseries) :: r
r = prepare_returns(s, opt_r(rf, 0.0_dp), opt_i(periods, 252))
rar = cagr(r, compounded=compounded)/exposure(r)
end function rar

real(kind=dp) function skew(s)
type(tseries), intent(in) :: s
type(tseries) :: r
r = prepare_returns(s)
skew = nan_skew(r%values)
end function skew

!> excess kurtosis (pandas)
real(kind=dp) function kurtosis(s)
type(tseries), intent(in) :: s
type(tseries) :: r
r = prepare_returns(s)
kurtosis = nan_kurt(r%values)
end function kurtosis

!> CAGR over the maximum drawdown
real(kind=dp) function calmar(s, compounded, periods)
type(tseries), intent(in) :: s
logical, intent(in), optional :: compounded
integer, intent(in), optional :: periods
type(tseries) :: r
r = prepare_returns(s)
calmar = cagr(r, compounded=compounded, periods=periods)/abs(max_drawdown(r))
end function calmar

!> drawdowns from the running maximum of the prices (from returns, base 1, with a
!> starting value of 1 before the first date)
function to_drawdown_series(s) result(dd)
type(tseries), intent(in) :: s
type(tseries) :: dd
type(tseries) :: p
real(kind=dp) :: peak
integer :: i
logical :: from_returns
from_returns = looks_like_returns(s%values)
p = prepare_prices(s)
dd%dates = p%dates
allocate (dd%values(size(p%values)))
if (from_returns) then
   peak = 1
else
   peak = p%values(1)
end if
do i = 1, size(p%values)
   peak = max(peak, p%values(i))
   dd%values(i) = p%values(i)/peak - 1
   if (.not. is_finite(dd%values(i)) .and. .not. is_nan(dd%values(i))) dd%values(i) = 0
   if (dd%values(i) == 0) dd%values(i) = 0
end do
end function to_drawdown_series

!> the maximum drawdown (negative)
real(kind=dp) function max_drawdown(s)
type(tseries), intent(in) :: s
type(tseries) :: dd
if (size(s%values) == 0) then
   max_drawdown = 0
   return
end if
dd = to_drawdown_series(s)
max_drawdown = min(0.0_dp, minval(dd%values))
end function max_drawdown

!> the root mean square of the drawdowns (over n - 1)
real(kind=dp) function ulcer_index(s)
type(tseries), intent(in) :: s
type(tseries) :: dd
dd = to_drawdown_series(s)
ulcer_index = sqrt(sum(dd%values**2, mask=.not. is_nan(dd%values))/(size(s%values) - 1))
end function ulcer_index

real(kind=dp) function ulcer_performance_index(s, rf)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: rf
real(kind=dp) :: u
u = ulcer_index(s)
if (u == 0) then
   ulcer_performance_index = nan()
else
   ulcer_performance_index = (comp(s%values) - opt_r(rf, 0.0_dp))/u
end if
end function ulcer_performance_index

!> the serenity index: total return over the ulcer index times a pitfall measure
real(kind=dp) function serenity_index(s, rf)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: rf
type(tseries) :: dd
real(kind=dp) :: sd, pitfall, den
sd = nan_std(s%values)
if (sd == 0) then
   serenity_index = nan()
   return
end if
dd = to_drawdown_series(s)
pitfall = -conditional_value_at_risk(dd)/sd
den = ulcer_index(s)*pitfall
if (den == 0) then
   serenity_index = nan()
else
   serenity_index = (nan_sum(s%values) - opt_r(rf, 0.0_dp))/den
end if
end function serenity_index

!> the probability of losing everything (from the win rate)
real(kind=dp) function risk_of_ruin(s)
type(tseries), intent(in) :: s
type(tseries) :: r
real(kind=dp) :: w
r = prepare_returns(s)
w = win_rate(r)
risk_of_ruin = ((1 - w)/(1 + w))**nan_count(r%values)
end function risk_of_ruin

!> parametric value at risk at confidence (0.95), sigma standard deviations
real(kind=dp) function value_at_risk(s, sigma, confidence)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: sigma, confidence
type(tseries) :: r
real(kind=dp) :: c
r = prepare_returns(s)
c = opt_r(confidence, 0.95_dp)
if (c > 1) c = c/100
value_at_risk = norm_ppf(1 - c, nan_mean(r%values), opt_r(sigma, 1.0_dp)*nan_std(r%values))
end function value_at_risk

!> the expected shortfall (CVaR) at confidence, 'parametric' (Gaussian, default) or
!> 'historical'
real(kind=dp) function conditional_value_at_risk(s, sigma, confidence, method) result(v)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: sigma, confidence
character(len=*), intent(in), optional :: method
type(tseries) :: r
real(kind=dp), allocatable :: x(:)
real(kind=dp) :: c, alpha, mu, sd, q
character(len=:), allocatable :: m
m = 'parametric'
if (present(method)) m = method
if (m /= 'parametric' .and. m /= 'historical') call qs_error("method must be 'parametric' or 'historical'")
r = prepare_returns(s)
c = opt_r(confidence, 0.95_dp)
if (c > 1) c = c/100
alpha = 1 - c
x = pack(r%values, .not. is_nan(r%values))
if (size(x) == 0) then
   v = nan()
   return
end if
if (m == 'historical') then
   q = quantile(x, alpha)
   v = nan_mean(pack(x, x <= q))
   return
end if
mu = sum(x)/size(x)
sd = opt_r(sigma, 1.0_dp)*nan_std(x)
if (sd == 0 .or. is_nan(sd)) then
   v = mu
else
   v = mu - sd*norm_pdf(norm_ppf(alpha))/alpha
end if
end function conditional_value_at_risk

!> the ratio of the cutoff and 1 - cutoff quantiles (0.95)
real(kind=dp) function tail_ratio(s, cutoff)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: cutoff
type(tseries) :: r
real(kind=dp) :: c, up, lo
r = prepare_returns(s)
c = opt_r(cutoff, 0.95_dp)
up = quantile(r%values, c)
lo = quantile(r%values, 1 - c)
if (is_nan(up) .or. is_nan(lo) .or. lo == 0) then
   tail_ratio = nan()
else
   tail_ratio = abs(up/lo)
end if
end function tail_ratio

!> average win over average loss
real(kind=dp) function payoff_ratio(s)
type(tseries), intent(in) :: s
real(kind=dp) :: l
l = avg_loss(s)
if (l == 0) then
   payoff_ratio = nan()
else
   payoff_ratio = avg_win(s)/abs(l)
end if
end function payoff_ratio

real(kind=dp) function profit_ratio(s)
type(tseries), intent(in) :: s
type(tseries) :: r
real(kind=dp), allocatable :: w(:), l(:)
real(kind=dp) :: wr, lr
r = prepare_returns(s)
w = pack(r%values, r%values >= 0)
l = pack(r%values, r%values < 0)
if (size(w) == 0) then
   profit_ratio = 0
   return
end if
if (size(l) == 0) then
   profit_ratio = nan()
   return
end if
wr = abs(sum(w)/size(w)/size(w))
lr = abs(sum(l)/size(l)/size(l))
if (lr == 0) then
   profit_ratio = nan()
else
   profit_ratio = wr/lr
end if
end function profit_ratio

!> gains over losses (infinite with no losses, unless table is true: then as in
!> quantstats' metrics table, 0 for gains without losses and NaN for neither)
real(kind=dp) function profit_factor(s, table)
type(tseries), intent(in) :: s
logical, intent(in), optional :: table
type(tseries) :: r
real(kind=dp) :: w, l
r = prepare_returns(s)
w = sum(r%values, mask=r%values >= 0)
l = abs(sum(r%values, mask=r%values < 0))
if (l == 0) then
   if (opt_l(table, .false.)) then
      if (w == 0) then
         profit_factor = nan()
      else
         profit_factor = 0
      end if
   else if (w == 0) then
      profit_factor = 0
   else
      profit_factor = pos_inf()
   end if
else
   profit_factor = w/l
end if
end function profit_factor

real(kind=dp) function cpc_index(s, table)
type(tseries), intent(in) :: s
logical, intent(in), optional :: table
cpc_index = profit_factor(s, table)*win_rate(s)*payoff_ratio(s)
end function cpc_index

real(kind=dp) function common_sense_ratio(s, table)
type(tseries), intent(in) :: s
logical, intent(in), optional :: table
common_sense_ratio = profit_factor(s, table)*tail_ratio(s)
end function common_sense_ratio

real(kind=dp) function outlier_win_ratio(s, q)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: q
type(tseries) :: r
real(kind=dp) :: m
r = prepare_returns(s)
m = nan_mean(pack(r%values, r%values >= 0))
if (is_nan(m) .or. m == 0) then
   outlier_win_ratio = nan()
else
   outlier_win_ratio = quantile(r%values, opt_r(q, 0.99_dp))/m
end if
end function outlier_win_ratio

real(kind=dp) function outlier_loss_ratio(s, q)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: q
type(tseries) :: r
real(kind=dp) :: m
r = prepare_returns(s)
m = nan_mean(pack(r%values, r%values < 0))
if (is_nan(m) .or. m == 0) then
   outlier_loss_ratio = nan()
else
   outlier_loss_ratio = quantile(r%values, opt_r(q, 0.01_dp))/m
end if
end function outlier_loss_ratio

!> total (summed) return over the maximum drawdown
real(kind=dp) function recovery_factor(s, rf)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: rf
type(tseries) :: r
real(kind=dp) :: m
r = prepare_returns(s)
m = max_drawdown(r)
if (m == 0) then
   recovery_factor = nan()
else
   recovery_factor = abs(nan_sum(r%values) - opt_r(rf, 0.0_dp))/abs(m)
end if
end function recovery_factor

real(kind=dp) function risk_return_ratio(s)
type(tseries), intent(in) :: s
type(tseries) :: r
real(kind=dp) :: sd
r = prepare_returns(s)
sd = nan_std(r%values)
if (sd == 0) then
   risk_return_ratio = nan()
else
   risk_return_ratio = nan_mean(r%values)/sd
end if
end function risk_return_ratio

!> the Kelly criterion: the fraction of capital to bet
real(kind=dp) function kelly_criterion(s)
type(tseries), intent(in) :: s
real(kind=dp) :: wlr, wp
wlr = payoff_ratio(s)
wp = win_rate(s)
if (wlr == 0 .or. is_nan(wlr)) then
   kelly_criterion = nan()
else
   kelly_criterion = (wlr*wp - (1 - wp))/wlr
end if
end function kelly_criterion

!> R squared of the returns against the benchmark
real(kind=dp) function r_squared(s, benchmark)
type(tseries), intent(in) :: s, benchmark
type(tseries) :: r, b
real(kind=dp), allocatable :: x(:), y(:)
real(kind=dp) :: mx, my, rr
r = prepare_returns(s)
b = prepare_benchmark(benchmark, r%dates)
call paired(r, b, x, y)
mx = sum(x)/size(x)
my = sum(y)/size(y)
rr = sum((x - mx)*(y - my))/sqrt(sum((x - mx)**2)*sum((y - my)**2))
r_squared = rr**2
end function r_squared

!> mean over standard deviation of the returns less the benchmark's (not annualized)
real(kind=dp) function information_ratio(s, benchmark)
type(tseries), intent(in) :: s, benchmark
type(tseries) :: r, b
real(kind=dp), allocatable :: d(:)
real(kind=dp) :: sd
r = prepare_returns(s)
b = prepare_benchmark(benchmark, r%dates)
d = r%values - align(b, r%dates)
sd = nan_std(d)
if (sd /= 0) then
   information_ratio = nan_mean(d)/sd
else
   information_ratio = 0
end if
end function information_ratio

!> the returns above the q quantile, or below it (remove_outliers)
function outliers(s, q) result(o)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: q
type(tseries) :: o
real(kind=dp) :: t
t = quantile(s%values, opt_r(q, 0.95_dp))
o%dates = pack(s%dates, s%values > t)
o%values = pack(s%values, s%values > t)
end function outliers

function remove_outliers(s, q) result(o)
type(tseries), intent(in) :: s
real(kind=dp), intent(in), optional :: q
type(tseries) :: o
real(kind=dp) :: t
t = quantile(s%values, opt_r(q, 0.95_dp))
o%dates = pack(s%dates, s%values < t)
o%values = pack(s%values, s%values < t)
end function remove_outliers

!> the percentile rank of each price among the last window prices
function pct_rank(s, window) result(out)
type(tseries), intent(in) :: s
integer, intent(in), optional :: window
type(tseries) :: out
integer :: w, i, j, nv
real(kind=dp) :: less, eq
w = opt_i(window, 60)
out%dates = s%dates
allocate (out%values(size(s%values)))
do i = 1, size(s%values)
   less = 0
   eq = 0
   nv = 0
   do j = max(1, i - w + 1), i
      if (is_nan(s%values(j))) cycle
      nv = nv + 1
      if (s%values(j) < s%values(i)) less = less + 1
      if (s%values(j) == s%values(i)) eq = eq + 1
   end do
   ! pandas rank(pct=True), average method, over the window including missing shifts
   out%values(i) = (less + (eq + 1)/2)/nv*100
end do
end function pct_rank

!> returns by year (rows) and month (columns 1..12), and the year's (column 13);
!> years gives the rows
subroutine monthly_returns(s, table, years, eoy, compounded)
type(tseries), intent(in) :: s
real(kind=dp), allocatable, intent(out) :: table(:, :)
integer, allocatable, intent(out) :: years(:)
logical, intent(in), optional :: eoy, compounded
type(tseries) :: r
real(kind=dp), allocatable :: mv(:), yv(:)
integer, allocatable :: mk(:), yk(:)
integer :: k, row
logical :: cmp, e
cmp = opt_l(compounded, .true.)
e = opt_l(eoy, .true.)
r = prepare_returns(s)
call aggregate_returns(r, period_monthly, mv, mk, compounded=cmp)
call aggregate_returns(r, period_yearly, yv, yk, compounded=cmp)
years = yk
allocate (table(size(yk), merge(13, 12, e)))
table = 0
do k = 1, size(mk)
   row = findloc(yk, mk(k)/100, dim=1)
   table(row, mod(mk(k), 100)) = mv(k)
end do
if (e) table(:, 13) = yv
end subroutine monthly_returns

!> yearly returns of the strategy and the benchmark (percent), their ratio and
!> whether the strategy won (compare with aggregate 'YE')
subroutine compare_eoy(s, benchmark, years, bench, strat, multiplier, won, compounded)
type(tseries), intent(in) :: s, benchmark
integer, allocatable, intent(out) :: years(:)
real(kind=dp), allocatable, intent(out) :: bench(:), strat(:), multiplier(:)
logical, allocatable, intent(out) :: won(:)
logical, intent(in), optional :: compounded
real(kind=dp), allocatable :: bv(:), sv(:)
integer, allocatable :: bk(:), sk(:)
integer :: i, j
call aggregate_returns(benchmark, period_yearly, bv, bk, compounded=compounded)
call aggregate_returns(s, period_yearly, sv, sk, compounded=compounded)
! the union of the years (an outer join, as pandas)
allocate (years(0))
do i = 1, size(bk)
   years = [years, bk(i)]
end do
do i = 1, size(sk)
   if (findloc(years, sk(i), dim=1) == 0) years = [years, sk(i)]
end do
call isort(years)
allocate (bench(size(years)), strat(size(years)), multiplier(size(years)), won(size(years)))
do i = 1, size(years)
   j = findloc(bk, years(i), dim=1)
   bench(i) = nan()
   if (j > 0) bench(i) = bv(j)*100
   j = findloc(sk, years(i), dim=1)
   strat(i) = nan()
   if (j > 0) strat(i) = sv(j)*100
   if (bench(i) == 0) then
      multiplier(i) = nan()
   else
      multiplier(i) = strat(i)/bench(i)
   end if
   won(i) = strat(i) >= bench(i)
end do
contains
subroutine isort(a)
integer, intent(inout) :: a(:)
integer :: p, q, t
do p = 2, size(a)
   t = a(p)
   q = p - 1
   do while (q >= 1)
      if (a(q) <= t) exit
      a(q + 1) = a(q)
      q = q - 1
   end do
   a(q + 1) = t
end do
end subroutine isort
end subroutine compare_eoy

!> the drawdown episodes of a drawdown series: start, valley and end dates, days
!> (calendar, inclusive), maximum drawdown and the maximum after dropping the 1%
!> largest (both percent)
function drawdown_details(dd) result(info)
type(tseries), intent(in) :: dd
type(drawdown_info) :: info
integer, allocatable :: starts(:), ends(:)
logical, allocatable :: no_dd(:)
real(kind=dp), allocatable :: seg(:), neg(:)
real(kind=dp) :: q
integer :: n, i, a, b, k, iv
n = size(dd%values)
no_dd = dd%values == 0
allocate (starts(0), ends(0))
do i = 2, n
   if (.not. no_dd(i) .and. no_dd(i - 1)) starts = [starts, i]
end do
do i = 1, n - 1
   if (no_dd(i + 1) .and. .not. no_dd(i)) ends = [ends, i]
end do
allocate (info%start(0), info%valley(0), info%end(0), info%days(0), info%max_drawdown(0), &
   info%max_drawdown_99(0))
if (size(starts) == 0) return
if (size(ends) > 0) then
   if (starts(1) > ends(1)) starts = [1, starts]
end if
if (size(ends) == 0) then
   ends = [n]
else if (starts(size(starts)) > ends(size(ends))) then
   ends = [ends, n]
end if
do k = 1, size(starts)
   a = starts(k)
   b = ends(k)
   seg = dd%values(a:b)
   iv = a - 1 + minloc(seg, dim=1)
   neg = -seg
   q = quantile(neg, 0.99_dp)
   info%start = [info%start, dd%dates(a)]
   info%valley = [info%valley, dd%dates(iv)]
   info%end = [info%end, dd%dates(b)]
   info%days = [info%days, dd%dates(b) - dd%dates(a) + 1]
   info%max_drawdown = [info%max_drawdown, minval(seg)*100]
   if (any(neg < q)) then
      info%max_drawdown_99 = [info%max_drawdown_99, -maxval(pack(neg, neg < q))*100]
   else
      info%max_drawdown_99 = [info%max_drawdown_99, nan()]
   end if
end do
end function drawdown_details

end module qs_stats
