!> Reports of quantstats (quantstats.reports), without charts: the metrics table of
!> a strategy (with a benchmark), formatted as quantstats does, and an HTML
!> tearsheet with quantstats' layout and style, in which a monthly returns table
!> colored as a heatmap takes the place of the charts. Tables can also be written
!> as CSV files.
module qs_reports
use qs_utils
use qs_stats
use ffn, only: date_to_ymd, add_months
implicit none
private
public :: metrics_table, metrics, py_round_str, comma_2f, html_table, metrics_html, write_metrics_csv, &
   write_tearsheet, eoy_table_html, drawdowns_table_html, monthly_table_html, &
   write_monthly_returns_csv, write_drawdowns_csv

!> a table of metrics: one row per metric (blank labels are separators), one
!> column per series (the benchmark first, as quantstats)
type :: metrics_table
   character(len=40), allocatable :: labels(:)
   character(len=40), allocatable :: columns(:)
   character(len=24), allocatable :: values(:, :)
end type metrics_table

contains

!> Python's str(round(x, 2)): 2 decimals, trailing zeros dropped (keeping one)
function py_round_str(x) result(s)
real(kind=dp), intent(in) :: x
character(len=:), allocatable :: s
character(len=48) :: buf
if (is_nan(x)) then
   s = 'nan'
   return
end if
if (.not. is_finite(x)) then
   s = merge('inf ', '-inf', x > 0)
   s = trim(s)
   return
end if
write (buf, '(f0.2)') x
s = trim(adjustl(buf))
if (s(1:1) == '.') s = '0'//s
if (s(1:2) == '-.') s = '-0'//s(2:)
if (s(len(s):len(s)) == '0') s = s(:len(s) - 1)
end function py_round_str

!> Python's '{:,.2f}'
function comma_2f(x) result(s)
real(kind=dp), intent(in) :: x
character(len=:), allocatable :: s
character(len=48) :: buf
character(len=:), allocatable :: ip, fp, out
integer :: k, n
logical :: neg
if (is_nan(x)) then
   s = 'nan'
   return
end if
write (buf, '(f0.2)') abs(x)
s = trim(adjustl(buf))
if (s(1:1) == '.') s = '0'//s
neg = x < 0 .and. s /= '0.00'
k = index(s, '.')
ip = s(:k - 1)
fp = s(k:)
out = ''
n = len(ip)
do k = 1, n
   out = out//ip(k:k)
   if (mod(n - k, 3) == 0 .and. k < n) out = out//','
end do
s = out//fp
if (neg) s = '-'//s
end function comma_2f

!> the cell text of a value of a metric named name: Python's str of the value
!> rounded to 2 decimals, '%' appended to names with %, as quantstats' html
function cell(name, x) result(s)
character(len=*), intent(in) :: name
real(kind=dp), intent(in) :: x
character(len=:), allocatable :: s
s = py_round_str(x)
if (index(name, '%') > 0) s = s//'%'
end function cell

!> quantstats' cleaning: NaN and infinite values as '-'
function clean(s) result(t)
character(len=*), intent(in) :: s
character(len=:), allocatable :: t
select case (trim(s))
case ('nan', 'nan%', '-nan', '-nan%', 'inf', 'inf%', '-inf', '-inf%')
   t = '-'
case default
   t = trim(s)
end select
end function clean

!> the label of a metric as quantstats' tearsheet shows it
function label_of(name) result(s)
character(len=*), intent(in) :: name
character(len=:), allocatable :: s
integer :: k
if (index(name, '~') > 0) then
   s = ''
   return
end if
s = name
k = index(s, '*int')
if (k > 0) s = s(:k - 1)//s(k + 4:)
if (index(s, '%') > 0) s = s(:len(s) - 1)
k = index(s, ' %')
do while (k > 0)
   s = s(:k - 1)//s(k + 2:)
   k = index(s, ' %')
end do
s = trim(adjustl(s))
end function label_of

!> the trailing values of s from date d on
function since(s, d) result(t)
type(tseries), intent(in) :: s
integer, intent(in) :: d
type(tseries) :: t
t%dates = pack(s%dates, s%dates >= d)
t%values = pack(s%values, s%dates >= d)
end function since

integer function round_half_even(x)
real(kind=dp), intent(in) :: x
real(kind=dp) :: f
f = floor(x)
if (x - f > 0.5_dp) then
   round_half_even = int(f) + 1
else if (x - f < 0.5_dp) then
   round_half_even = int(f)
else if (mod(f, 2.0_dp) == 0) then
   round_half_even = int(f)
else
   round_half_even = int(f) + 1
end if
end function round_half_even

!> quantstats' metrics table (mode 'basic' or 'full') of the returns r, with an
!> optional benchmark, as its tearsheet computes it (strings with '%' as shown);
!> r and the benchmark are returns (prepare them with prepare_returns)
function metrics(r_in, benchmark, rf, mode, compounded, periods_per_year, strategy_title, &
   benchmark_title, match) result(t)
type(tseries), intent(in) :: r_in
type(tseries), intent(in), optional :: benchmark
real(kind=dp), intent(in), optional :: rf
character(len=*), intent(in), optional :: mode, strategy_title, benchmark_title
logical, intent(in), optional :: compounded, match
integer, intent(in), optional :: periods_per_year
type(metrics_table) :: t
type(tseries) :: r, b
type(tseries), allocatable :: cols(:)
character(len=40), allocatable :: names(:)
character(len=24), allocatable :: vals(:, :)
character(len=:), allocatable :: md
real(kind=dp) :: rate, beta, alpha, mx, my, corr, pen
integer :: nc, c, wy, today, y, m, d, k, nr
logical :: full, cmp, has_b
type(drawdown_info), allocatable :: dd(:)
character(len=24), allocatable :: sv(:)
md = 'basic'
if (present(mode)) md = mode
full = md == 'full'
cmp = .true.
if (present(compounded)) cmp = compounded
rate = 0
if (present(rf)) rate = rf
wy = 252
if (present(periods_per_year)) wy = periods_per_year
has_b = present(benchmark)
r%dates = pack(r_in%dates, .not. is_nan(r_in%values))
r%values = pack(r_in%values, .not. is_nan(r_in%values))
if (has_b) then
   b = prepare_benchmark(benchmark, r%dates)
   if (.true.) then
      if (present(match)) then
         if (match) call match_dates(r, b)
      else
         call match_dates(r, b)
      end if
   end if
   nc = 2
   allocate (cols(2))
   cols(1) = r
   cols(2)%dates = r%dates
   cols(2)%values = align_to(b, r%dates)
else
   nc = 1
   allocate (cols(1))
   cols(1) = r
end if
do c = 1, nc
   where (is_nan(cols(c)%values)) cols(c)%values = 0
end do
allocate (sv(nc))
allocate (names(0), vals(nc, 0))
do c = 1, nc
   sv(c) = yyyy_mm_dd(cols(c)%dates(1))
end do
call add('Start Period', sv)
do c = 1, nc
   sv(c) = yyyy_mm_dd(cols(c)%dates(size(cols(c)%dates)))
end do
call add('End Period', sv)
call addv('Risk-Free Rate %', [(rate*100, c=1, nc)])
call addv('Time in Market %', [(exposure(cols(c))*100, c=1, nc)])
call blank('~')
if (cmp) then
   do c = 1, nc
      sv(c) = comma_2f(comp(cols(c)%values)*100)//'%'
   end do
   call add('Cumulative Return %', sv)
else
   do c = 1, nc
      sv(c) = comma_2f(sum(cols(c)%values)*100)//'%'
   end do
   call add('Total Return %', sv)
end if
call addv('CAGR﹪%', [(cagr(cols(c), rate, cmp, wy)*100, c=1, nc)])
call blank('~~~~~~~~~~~~~~')
call addv('Sharpe', [(sharpe(cols(c), rate, wy, .true.), c=1, nc)])
call addv('Prob. Sharpe Ratio %', [(probabilistic_sharpe_ratio(cols(c), rate, wy)*100, c=1, nc)])
! quantstats applies the autocorrelation penalty of the first column (the
! strategy) to every column of its table
pen = autocorr_penalty(prepare_returns(cols(1), rate, wy))
if (full) call addv('Smart Sharpe', [(sharpe(cols(c), rate, wy, .true.)/pen, c=1, nc)])
call addv('Sortino', [(sortino(cols(c), rate, wy, .true.), c=1, nc)])
if (full) call addv('Smart Sortino', [(sortino(cols(c), rate, wy, .true.)/pen, c=1, nc)])
call addv('Sortino/√2', [(sortino(cols(c), rate, wy, .true.)/sqrt(2.0_dp), c=1, nc)])
if (full) call addv('Smart Sortino/√2', [(sortino(cols(c), rate, wy, .true.)/pen/sqrt(2.0_dp), &
   c=1, nc)])
call addv('Omega', [(omega(cols(c), rate, 0.0_dp, wy), c=1, nc)])
call blank('~~~~~~~~')
allocate (dd(nc))
do c = 1, nc
   dd(c) = drawdown_details(to_drawdown_series(cols(c)))
end do
call add('Max Drawdown %', [(dd_value(c, 1), c=1, nc)])
call add('Max DD Date', [(dd_value(c, 2), c=1, nc)])
call add('Max DD Period Start', [(dd_value(c, 3), c=1, nc)])
call add('Max DD Period End', [(dd_value(c, 4), c=1, nc)])
call add('Longest DD Days', [(dd_value(c, 5), c=1, nc)])
if (full) then
   call addv('Volatility (ann.) %', [(volatility(cols(c), wy, .true.)*100, c=1, nc)])
   if (has_b) then
      call addv('R^2', [(r_squared(cols(1), cols(2)), c=1, nc)])
      call addv('Information Ratio', [(information_ratio(cols(1), cols(2)), c=1, nc)])
   end if
   call addv('Calmar', [(calmar(cols(c), cmp, wy), c=1, nc)])
   call addv('Skew', [(skew(cols(c)), c=1, nc)])
   call addv('Kurtosis', [(kurtosis(cols(c)), c=1, nc)])
   call addv('Ulcer Performance Index', [(ulcer_performance_index(cols(c), rate), c=1, nc)])
   call addv('Risk-Adjusted Return %', [(rar(cols(c), rate, wy, cmp)*100, c=1, nc)])
   call addv('Risk-Return Ratio', [(risk_return_ratio(cols(c)), c=1, nc)])
   call blank('~~~~~~~~~~')
   call addv('Avg. Return %', [(avg_return(cols(c))*100, c=1, nc)])
   call addv('Avg. Win %', [(avg_win(cols(c))*100, c=1, nc)])
   call addv('Avg. Loss %', [(avg_loss(cols(c))*100, c=1, nc)])
   call addv('Win/Loss Ratio', [(payoff_ratio(cols(c)), c=1, nc)])
   call addv('Profit Ratio', [(profit_ratio(cols(c)), c=1, nc)])
   call blank('~~~~~~~~~~~')
   call addv('Expected Daily %%', [(expected_return(cols(c), compounded=cmp)*100, c=1, nc)])
   call addv('Expected Monthly %%', [(expected_return(cols(c), period_monthly, cmp)*100, c=1, nc)])
   call addv('Expected Yearly %%', [(expected_return(cols(c), period_yearly, cmp)*100, c=1, nc)])
   call addv('Kelly Criterion %', [(kelly_criterion(cols(c))*100, c=1, nc)])
   call addv('Risk of Ruin %', [(risk_of_ruin(cols(c)), c=1, nc)])
   call addv('Daily Value-at-Risk %', [(-abs(value_at_risk(cols(c))*100), c=1, nc)])
   call addv('Expected Shortfall (cVaR) %', [(-abs(conditional_value_at_risk(cols(c))*100), c=1, nc)])
end if
call blank('~~~~~~')
if (full) then
   call addv('Max Consecutive Wins *int', [(real(consecutive_wins(cols(c)), dp), c=1, nc)])
   call addv('Max Consecutive Losses *int', [(real(consecutive_losses(cols(c)), dp), c=1, nc)])
end if
call addv('Gain/Pain Ratio', [(gain_to_pain_ratio(cols(c)), c=1, nc)])
call addv('Gain/Pain (1M)', [(gain_to_pain_ratio(cols(c), .true.), c=1, nc)])
call blank('~~~~~~~')
call addv('Payoff Ratio', [(payoff_ratio(cols(c)), c=1, nc)])
call addv('Profit Factor', [(profit_factor(cols(c), .true.), c=1, nc)])
call addv('Common Sense Ratio', [(common_sense_ratio(cols(c), .true.), c=1, nc)])
call addv('CPC Index', [(cpc_index(cols(c), .true.), c=1, nc)])
call addv('Tail Ratio', [(tail_ratio(cols(c)), c=1, nc)])
call addv('Outlier Win Ratio', [(outlier_win_ratio(cols(c)), c=1, nc)])
call addv('Outlier Loss Ratio', [(outlier_loss_ratio(cols(c)), c=1, nc)])
call blank('~~')
today = r%dates(size(r%dates))
call date_to_ymd(today, y, m, d)
call addv('MTD %', [(period_return(cols(c), ymd_to_date_(y, m, 1)), c=1, nc)])
call addv('3M %', [(period_return(cols(c), add_months(today, -3)), c=1, nc)])
call addv('6M %', [(period_return(cols(c), add_months(today, -6)), c=1, nc)])
call addv('YTD %', [(period_return(cols(c), ymd_to_date_(y, 1, 1)), c=1, nc)])
call addv('1Y %', [(period_return(cols(c), add_months(today, -12)), c=1, nc)])
call addv('3Y (ann.) %', [(cagr(since(cols(c), add_months(today, -35)), 0.0_dp, cmp, wy)*100, c=1, nc)])
call addv('5Y (ann.) %', [(cagr(since(cols(c), add_months(today, -59)), 0.0_dp, cmp, wy)*100, c=1, nc)])
call addv('10Y (ann.) %', [(cagr(since(cols(c), add_months(today, -119)), 0.0_dp, cmp, wy)*100, c=1, nc)])
call addv('All-time (ann.) %', [(cagr(cols(c), 0.0_dp, cmp, wy)*100, c=1, nc)])
if (full) then
   call blank('~~~')
   call addv('Best Day %', [(best(cols(c), compounded=cmp)*100, c=1, nc)])
   call addv('Worst Day %', [(worst(cols(c))*100, c=1, nc)])
   call addv('Best Month %', [(best(cols(c), period_monthly, cmp)*100, c=1, nc)])
   call addv('Worst Month %', [(worst(cols(c), period_monthly)*100, c=1, nc)])
   call addv('Best Year %', [(best(cols(c), period_yearly, cmp)*100, c=1, nc)])
   call addv('Worst Year %', [(worst(cols(c), period_yearly, cmp)*100, c=1, nc)])
end if
call blank('~~~~')
call add('Avg. Drawdown %', [(dd_value(c, 6), c=1, nc)])
call add('Avg. Drawdown Days', [(dd_value(c, 7), c=1, nc)])
call addv('Recovery Factor', [(recovery_factor(cols(c)), c=1, nc)])
call addv('Ulcer Index', [(ulcer_index(cols(c)), c=1, nc)])
call addv('Serenity Index', [(serenity_index(cols(c), rate), c=1, nc)])
if (full) then
   call blank('~~~~~')
   call addv('Avg. Up Month %', [(avg_win(cols(c), period_monthly, cmp)*100, c=1, nc)])
   call addv('Avg. Down Month %', [(avg_loss(cols(c), period_monthly, cmp)*100, c=1, nc)])
   call addv('Win Days %%', [(win_rate(cols(c))*100, c=1, nc)])
   call addv('Win Month %%', [(win_rate(cols(c), period_monthly, cmp)*100, c=1, nc)])
   call addv('Win Quarter %%', [(win_rate(cols(c), period_quarterly, cmp)*100, c=1, nc)])
   call addv('Win Year %%', [(win_rate(cols(c), period_yearly, cmp)*100, c=1, nc)])
   if (has_b) then
      call blank('~~~~~~~~~~~~')
      call greeks(cols(1), cols(2), beta, alpha, real(wy, dp))
      sv(1) = py_round_str(beta)
      sv(2) = '-'
      call add('Beta', sv)
      sv(1) = py_round_str(alpha)
      call add('Alpha', sv)
      mx = sum(cols(1)%values)/size(cols(1)%values)
      my = sum(cols(2)%values)/size(cols(2)%values)
      corr = sum((cols(1)%values - mx)*(cols(2)%values - my))/ &
         sqrt(sum((cols(1)%values - mx)**2)*sum((cols(2)%values - my)**2))
      sv(1) = py_round_str(100*corr)//'%'
      call add('Correlation', sv)
      sv(1) = py_round_str(treynor_ratio(cols(1), cols(2), real(wy, dp), rate)*100)//'%'
      call add('Treynor Ratio', sv)
   end if
end if
! labels and column order (the benchmark first), as quantstats' tearsheet
nr = size(names)
allocate (t%labels(nr), t%values(nr, nc), t%columns(nc))
do k = 1, nr
   t%labels(k) = label_of(trim(names(k)))
end do
if (has_b) then
   t%columns(1) = 'Benchmark'
   if (present(benchmark_title)) t%columns(1) = benchmark_title
   t%columns(2) = 'Strategy'
   if (present(strategy_title)) t%columns(2) = strategy_title
   t%values(:, 1) = vals(2, :)
   t%values(:, 2) = vals(1, :)
else
   t%columns(1) = 'Strategy'
   if (present(strategy_title)) t%columns(1) = strategy_title
   t%values(:, 1) = vals(1, :)
end if
contains
subroutine append(name, v)
character(len=*), intent(in) :: name
character(len=24), intent(in) :: v(:)
character(len=24), allocatable :: tmp(:, :)
integer :: n
n = size(names)
names = [character(len=40) :: names, name]
allocate (tmp(nc, n + 1))
if (n > 0) tmp(:, 1:n) = vals
tmp(:, n + 1) = v
call move_alloc(tmp, vals)
end subroutine append
subroutine add(name, v)
character(len=*), intent(in) :: name, v(:)
character(len=24) :: w(nc)
integer :: i
do i = 1, nc
   w(i) = clean(v(i))
   if (index(name, '%') > 0 .and. w(i) /= '-' .and. name /= 'Max Drawdown %' .and. &
      name /= 'Avg. Drawdown %') then
      if (index(trim(w(i)), '%') == 0) w(i) = trim(w(i))//'%'
   end if
end do
call append(name, w)
end subroutine add
subroutine addv(name, x)
character(len=*), intent(in) :: name
real(kind=dp), intent(in) :: x(:)
character(len=24) :: w(nc)
integer :: i
do i = 1, nc
   if (index(name, '*int') > 0 .and. is_finite(x(i))) then
      write (w(i), '(i0)') nint(x(i))
   else
      w(i) = clean(cell(name, x(i)))
   end if
end do
call append(name, w)
end subroutine addv
subroutine blank(name)
character(len=*), intent(in) :: name
character(len=24) :: w(nc)
w = ''
call append(name, w)
end subroutine blank
!> drawdown summary k of column c: max drawdown, its valley, start and end, the
!> longest days, the average drawdown and average days
function dd_value(c, k) result(s)
integer, intent(in) :: c, k
character(len=24) :: s
integer :: i
if (size(dd(c)%start) == 0) then
   s = '-'
   return
end if
i = minloc(dd(c)%max_drawdown, dim=1)
select case (k)
case (1); s = py_round_str(dd(c)%max_drawdown(i))//'%'
case (2); s = yyyy_mm_dd(dd(c)%valley(i))
case (3); s = yyyy_mm_dd(dd(c)%start(i))
case (4); s = yyyy_mm_dd(dd(c)%end(i))
case (5); write (s, '(i0)') maxval(dd(c)%days)
case (6); s = py_round_str(sum(dd(c)%max_drawdown)/size(dd(c)%max_drawdown))//'%'
case default
   write (s, '(i0)') round_half_even(real(sum(dd(c)%days), dp)/size(dd(c)%days))
end select
end function dd_value
real(kind=dp) function period_return(s, d0)
type(tseries), intent(in) :: s
integer, intent(in) :: d0
type(tseries) :: p
p = since(s, d0)
if (cmp) then
   period_return = comp(p%values)*100
else
   period_return = sum(p%values)*100
end if
end function period_return
end function metrics

integer function ymd_to_date_(y, m, d)
use ffn, only: ymd_to_date
integer, intent(in) :: y, m, d
ymd_to_date_ = ymd_to_date(y, m, d)
end function ymd_to_date_

!> the values of b on the given dates (NaN where missing)
function align_to(b, dates) result(v)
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
end function align_to

!> an HTML table as quantstats writes them (tabulate's html format, cleaned)
function html_table(header, cells) result(s)
character(len=*), intent(in) :: header(:), cells(:, :)
character(len=:), allocatable :: s
integer :: i, j
character(len=*), parameter :: nl = new_line('a')
s = '<table>'//nl//'<thead>'//nl//'<tr>'
do j = 1, size(header)
   s = s//'<th>'//trim(header(j))//'</th>'
end do
s = s//'</tr>'//nl//'</thead>'//nl//'<tbody>'//nl
do i = 1, size(cells, 1)
   s = s//'<tr>'
   do j = 1, size(cells, 2)
      s = s//'<td>'//trim(adjustl(cells(i, j)))//'</td>'
   end do
   s = s//'</tr>'//nl
end do
s = s//'</tbody>'//nl//'</table>'
end function html_table

!> the metrics table in HTML (without the start and end rows), separators as rules
function metrics_html(t) result(s)
type(metrics_table), intent(in) :: t
character(len=:), allocatable :: s
character(len=64), allocatable :: cells(:, :)
character(len=64), allocatable :: header(:)
character(len=16) :: rule, empty
integer :: i, nc, nr
nc = size(t%columns)
nr = size(t%labels) - 2
allocate (cells(nr, nc + 1), header(nc + 1))
header(1) = 'Metric'
header(2:) = t%columns
do i = 1, nr
   cells(i, 1) = t%labels(i + 2)
   cells(i, 2:) = t%values(i + 2, :)
end do
s = html_table(header, cells)
empty = ''
write (rule, '(i0)') nc + 1
s = replace_all(s, '<tr>'//repeat('<td></td>', nc + 1)//'</tr>', &
   '<tr><td colspan="'//trim(rule)//'"><hr></td></tr>')
if (.false.) s = s//empty
end function metrics_html

function replace_all(s, a, b) result(t)
character(len=*), intent(in) :: s, a, b
character(len=:), allocatable :: t
integer :: k, p
t = ''
p = 1
do
   k = index(s(p:), a)
   if (k == 0) exit
   t = t//s(p:p + k - 2)//b
   p = p + k - 1 + len(a)
end do
t = t//s(p:)
end function replace_all

!> a number with 2 decimals as tabulate's floatfmt '.2f' writes it
function f2(x) result(s)
real(kind=dp), intent(in) :: x
character(len=:), allocatable :: s
character(len=48) :: buf
if (is_nan(x)) then
   s = 'nan'
   return
end if
write (buf, '(f0.2)') x
s = trim(adjustl(buf))
if (s(1:1) == '.') s = '0'//s
if (s(1:2) == '-.') s = '-0'//s(2:)
end function f2

function int_str(k) result(s)
integer, intent(in) :: k
character(len=:), allocatable :: s
character(len=16) :: buf
write (buf, '(i0)') k
s = trim(buf)
end function int_str

!> the end-of-year returns table of the tearsheet: against the benchmark (its
!> returns, the strategy's, their ratio and whether the strategy won), or the
!> yearly sum and compounded return without one
function eoy_table_html(r, benchmark, strategy_title, benchmark_title) result(s)
type(tseries), intent(in) :: r
type(tseries), intent(in), optional :: benchmark
character(len=*), intent(in), optional :: strategy_title, benchmark_title
character(len=:), allocatable :: s
character(len=64), allocatable :: cells(:, :), header(:)
integer, allocatable :: years(:), yk(:)
real(kind=dp), allocatable :: bv(:), sv(:), mult(:), sums(:), comps(:)
logical, allocatable :: won(:)
integer :: i
if (present(benchmark)) then
   call compare_eoy(r, benchmark, years, bv, sv, mult, won)
   allocate (cells(size(years), 5), header(5))
   header = [character(len=64) :: 'Year', 'Benchmark', 'Strategy', 'Multiplier', 'Won']
   if (present(benchmark_title)) header(2) = benchmark_title
   if (present(strategy_title)) header(3) = strategy_title
   do i = 1, size(years)
      cells(i, :) = [character(len=64) :: int_str(years(i)), f2(bv(i)), f2(sv(i)), f2(mult(i)), &
         merge('+', '-', won(i))]
   end do
else
   call aggregate_returns(r, period_yearly, sums, yk, compounded=.false.)
   call aggregate_returns(r, period_yearly, comps, compounded=.true.)
   allocate (cells(size(yk), 3), header(3))
   header = [character(len=64) :: 'Year', 'Return', 'Cumulative']
   do i = 1, size(yk)
      cells(i, :) = [character(len=64) :: int_str(yk(i)), f2(sums(i)*100), f2(comps(i)*100)]
   end do
end if
s = html_table(header, cells)
end function eoy_table_html

!> the worst n (10) drawdowns: start, recovery, drawdown (percent) and days
function drawdowns_table_html(r, n) result(s)
type(tseries), intent(in) :: r
integer, intent(in), optional :: n
character(len=:), allocatable :: s
character(len=64), allocatable :: cells(:, :)
type(drawdown_info) :: dd
integer, allocatable :: order(:)
integer :: i, k, m
m = 10
if (present(n)) m = n
dd = drawdown_details(to_drawdown_series(r))
order = sort_order(dd%max_drawdown)
k = min(m, size(order))
allocate (cells(k, 4))
do i = 1, k
   cells(i, :) = [character(len=64) :: yyyy_mm_dd(dd%start(order(i))), yyyy_mm_dd(dd%end(order(i))), &
      f2(dd%max_drawdown(order(i))), int_str(dd%days(order(i)))]
end do
s = html_table([character(len=64) :: 'Started', 'Recovered', 'Drawdown', 'Days'], cells)
end function drawdowns_table_html

!> the stable ascending order of x
function sort_order(x) result(idx)
real(kind=dp), intent(in) :: x(:)
integer, allocatable :: idx(:)
integer :: i, j, t
idx = [(i, i=1, size(x))]
do i = 2, size(x)
   t = idx(i)
   j = i - 1
   do while (j >= 1)
      if (x(idx(j)) <= x(t)) exit
      idx(j + 1) = idx(j)
      j = j - 1
   end do
   idx(j + 1) = t
end do
end function sort_order

!> monthly returns (percent) by year with the year's return, as an HTML table with
!> cells shaded red (losses) to green (gains), in the manner of quantstats' heatmap
function monthly_table_html(r, compounded) result(s)
type(tseries), intent(in) :: r
logical, intent(in), optional :: compounded
character(len=:), allocatable :: s
real(kind=dp), allocatable :: table(:, :)
integer, allocatable :: years(:)
real(kind=dp) :: top
integer :: i, j
character(len=*), parameter :: nl = new_line('a')
call monthly_returns(r, table, years, .true., compounded)
top = maxval(abs(table(:, 1:12)))
if (top == 0) top = 1
s = '<table class="monthly">'//nl//'<thead>'//nl//'<tr><th>Year</th>'
do j = 1, 12
   s = s//'<th>'//upper(month_name(j))//'</th>'
end do
s = s//'<th>EOY</th></tr>'//nl//'</thead>'//nl//'<tbody>'//nl
do i = 1, size(years)
   s = s//'<tr><td>'//int_str(years(i))//'</td>'
   do j = 1, 13
      if (j <= 12) then
         s = s//'<td style="background:'//shade(table(i, j)/top)//'">'//f2(table(i, j)*100)//'</td>'
      else
         s = s//'<td><b>'//f2(table(i, j)*100)//'</b></td>'
      end if
   end do
   s = s//'</tr>'//nl
end do
s = s//'</tbody>'//nl//'</table>'
contains
function upper(x) result(u)
character(len=*), intent(in) :: x
character(len=len(x)) :: u
integer :: k
u = x
do k = 1, len(x)
   if (u(k:k) >= 'a' .and. u(k:k) <= 'z') u(k:k) = achar(iachar(u(k:k)) - 32)
end do
end function upper
!> a color from red (-1) through white (0) to green (1)
function shade(v) result(c)
real(kind=dp), intent(in) :: v
character(len=7) :: c
integer :: rr, gg, bb
real(kind=dp) :: a
a = min(1.0_dp, abs(v))
if (v >= 0) then
   rr = nint(255*(1 - 0.6_dp*a)); gg = nint(255*(1 - 0.25_dp*a)); bb = nint(255*(1 - 0.6_dp*a))
else
   rr = nint(255*(1 - 0.15_dp*a)); gg = nint(255*(1 - 0.6_dp*a)); bb = nint(255*(1 - 0.6_dp*a))
end if
write (c, '("#",3z2.2)') rr, gg, bb
end function shade
end function monthly_table_html

!> the metrics table as CSV (Metric, then one column per series)
subroutine write_metrics_csv(path, t)
character(len=*), intent(in) :: path
type(metrics_table), intent(in) :: t
integer :: u, i, j
open (newunit=u, file=path, status='replace', action='write', encoding='UTF-8')
write (u, '(a)', advance='no') 'Metric'
do j = 1, size(t%columns)
   write (u, '(a)', advance='no') ','//trim(t%columns(j))
end do
write (u, '(a)') ''
do i = 1, size(t%labels)
   if (len_trim(t%labels(i)) == 0) cycle
   write (u, '(a)', advance='no') csv_field(t%labels(i))
   do j = 1, size(t%columns)
      write (u, '(a)', advance='no') ','//csv_field(t%values(i, j))
   end do
   write (u, '(a)') ''
end do
close (u)
end subroutine write_metrics_csv

function csv_field(x) result(s)
character(len=*), intent(in) :: x
character(len=:), allocatable :: s
if (index(x, ',') > 0) then
   s = '"'//trim(x)//'"'
else
   s = trim(x)
end if
end function csv_field

!> monthly returns (fractions) by year, with the year's, as CSV
subroutine write_monthly_returns_csv(path, r, compounded)
character(len=*), intent(in) :: path
type(tseries), intent(in) :: r
logical, intent(in), optional :: compounded
real(kind=dp), allocatable :: table(:, :)
integer, allocatable :: years(:)
integer :: u, i, j
character(len=32) :: buf
call monthly_returns(r, table, years, .true., compounded)
open (newunit=u, file=path, status='replace', action='write')
write (u, '(a)') 'Year,JAN,FEB,MAR,APR,MAY,JUN,JUL,AUG,SEP,OCT,NOV,DEC,EOY'
do i = 1, size(years)
   write (u, '(i0)', advance='no') years(i)
   do j = 1, 13
      write (buf, '(g0)') table(i, j)
      write (u, '(a)', advance='no') ','//trim(adjustl(buf))
   end do
   write (u, '(a)') ''
end do
close (u)
end subroutine write_monthly_returns_csv

!> all drawdown episodes as CSV
subroutine write_drawdowns_csv(path, r)
character(len=*), intent(in) :: path
type(tseries), intent(in) :: r
type(drawdown_info) :: dd
integer :: u, i
dd = drawdown_details(to_drawdown_series(r))
open (newunit=u, file=path, status='replace', action='write')
write (u, '(a)') 'start,valley,end,days,max drawdown,99% max drawdown'
do i = 1, size(dd%start)
   write (u, '(a,i0,a)') yyyy_mm_dd(dd%start(i))//','//yyyy_mm_dd(dd%valley(i))//','// &
      yyyy_mm_dd(dd%end(i))//',', dd%days(i), ','//py_round_str(dd%max_drawdown(i))//','// &
      py_round_str(dd%max_drawdown_99(i))
end do
close (u)
end subroutine write_drawdowns_csv

!> an HTML tearsheet of the returns r (prices are converted), with an optional
!> benchmark: quantstats' layout, its metrics, end-of-year and drawdown tables,
!> and a monthly returns table in place of the charts
subroutine write_tearsheet(path, r_in, benchmark, rf, title, periods_per_year, compounded, &
   strategy_title, benchmark_title)
character(len=*), intent(in) :: path
type(tseries), intent(in) :: r_in
type(tseries), intent(in), optional :: benchmark
real(kind=dp), intent(in), optional :: rf
character(len=*), intent(in), optional :: title, strategy_title, benchmark_title
integer, intent(in), optional :: periods_per_year
logical, intent(in), optional :: compounded
type(tseries) :: r, b
type(metrics_table) :: t
character(len=:), allocatable :: ttl, params, st, bt, html
real(kind=dp) :: rate
integer :: u, wy
logical :: cmp
character(len=*), parameter :: nl = new_line('a')
rate = 0
if (present(rf)) rate = rf
wy = 252
if (present(periods_per_year)) wy = periods_per_year
cmp = .true.
if (present(compounded)) cmp = compounded
ttl = 'Strategy Tearsheet'
if (present(title)) ttl = title
if (cmp) ttl = ttl//' (Compounded)'
st = 'Strategy'
if (present(strategy_title)) st = strategy_title
bt = 'Benchmark'
if (present(benchmark_title)) bt = benchmark_title
r = prepare_returns(r_in)
r%dates = pack(r%dates, .not. is_nan(r%values))
r%values = pack(r%values, .not. is_nan(r%values))
params = ''
if (present(benchmark)) then
   b = prepare_benchmark(benchmark, r%dates)
   call match_dates(r, b)
   params = 'Benchmark: '//upper(bt)//' &bull; '
end if
params = params//'Periods/Year: '//int_str(wy)//' &bull; RF: '//pct1(rate)//' | '
if (present(benchmark)) then
   t = metrics(r, b, rate, 'full', cmp, wy, st, bt, .false.)
else
   t = metrics(r, rf=rate, mode='full', compounded=cmp, periods_per_year=wy, strategy_title=st)
end if
html = header_html()
html = html//'    <div class="container">'//nl//nl
html = html//'        <h1>'//ttl//' <dt>'//date_e(r%dates(1))//' - '//date_e(r%dates(size(r%dates)))
if (present(benchmark)) html = html//' (matched dates)'
html = html//'</dt></h1>'//nl
html = html//'        <h4>'//params//'Generated by fquantstats, a Fortran translation of '// &
   '<a href="https://github.com/ranaroussi/quantstats">QuantStats</a></h4>'//nl//'        <hr>'//nl//nl
html = html//'        <div id="left">'//nl//'            <h3>Monthly Returns (%)</h3>'//nl
html = html//monthly_table_html(r, cmp)//nl//'        </div>'//nl//nl
html = html//'        <div id="right">'//nl//'            <h3>Key Performance Metrics</h3>'//nl
html = html//metrics_html(t)//nl//nl//'            <div id="eoy">'
if (present(benchmark)) then
   ! the yearly returns of the whole benchmark, as quantstats
   html = html//'<h3>EOY Returns vs Benchmark</h3>'//nl//eoy_table_html(r, &
      prepare_returns(benchmark), st, bt)
else
   html = html//'<h3>EOY Returns</h3>'//nl//eoy_table_html(r)
end if
html = html//'</div>'//nl//nl//'            <div id="ddinfo">'//nl//'                <h3>Worst 10 Drawdowns</h3>'//nl
html = html//drawdowns_table_html(r)//nl//'            </div>'//nl//'        </div>'//nl//nl
html = html//'    </div>'//nl//'</body>'//nl//'</html>'//nl
open (newunit=u, file=path, status='replace', action='write', access='stream', form='unformatted')
write (u) html
close (u)
contains
function upper(x) result(s)
character(len=*), intent(in) :: x
character(len=len(x)) :: s
integer :: k
s = x
do k = 1, len(x)
   if (s(k:k) >= 'a' .and. s(k:k) <= 'z') s(k:k) = achar(iachar(s(k:k)) - 32)
end do
end function upper
!> Python's f'{x:.1%}'
function pct1(x) result(s)
real(kind=dp), intent(in) :: x
character(len=:), allocatable :: s
character(len=32) :: buf
write (buf, '(f0.1)') x*100
s = trim(adjustl(buf))
if (s(1:1) == '.') s = '0'//s
s = s//'%'
end function pct1
!> strftime('%e %b, %Y')
function date_e(d) result(s)
integer, intent(in) :: d
character(len=:), allocatable :: s
integer :: y, m, dd
character(len=16) :: buf
call date_to_ymd(d, y, m, dd)
write (buf, '(i2," ",a," ",i0)') dd, month_name(m)//',', y
s = buf(1:len_trim(buf))
end function date_e
end subroutine write_tearsheet

!> the head of quantstats' report template (its style, Apache License 2.0)
function header_html() result(s)
character(len=:), allocatable :: s
character(len=*), parameter :: nl = new_line('a')
s = '<!-- generated by fquantstats, a Fortran translation of QuantStats -->'//nl// &
   '<!DOCTYPE html>'//nl//'<html lang="en">'//nl//nl//'<head>'//nl// &
   '    <meta charset="utf-8">'//nl// &
   '    <meta name="viewport" content="width=device-width, initial-scale=1, shrink-to-fit=no">'//nl// &
   '    <title>Tearsheet (generated by fquantstats)</title>'//nl// &
   '    <meta name="robots" content="noindex, nofollow">'//nl// &
   '    <style>'//nl// &
   '    body{-webkit-font-smoothing:antialiased;-moz-osx-font-smoothing:grayscale;margin:30px;'// &
   'background:#fff;color:#000}body,p,table,td,th{font:13px/1.4 Arial,sans-serif}.container{'// &
   'max-width:960px;margin:auto}img,svg{width:100%}h1,h2,h3,h4{font-weight:400;margin:0}h1 dt{'// &
   'display:inline;margin-left:10px;font-size:14px}h3{margin-bottom:10px;font-weight:700}h4{color:'// &
   'grey}h4 a{color:#09c;text-decoration:none}h4 a:hover{color:#069;text-decoration:underline}hr{'// &
   'margin:25px 0 40px;height:0;border:0;border-top:1px solid #ccc}#left{width:620px;margin-right:'// &
   '18px;float:left}#right{width:320px;float:right}table{margin:0 0 40px;border:0;border-spacing:0;'// &
   'width:100%}table td,table th{text-align:right;padding:4px 5px 3px 5px}table th{text-align:right;'// &
   'padding:6px 5px 5px 5px}table td:first-of-type,table th:first-of-type{text-align:left;'// &
   'padding-left:2px}table td:last-of-type,table th:last-of-type{text-align:right;padding-right:2px}'// &
   'td hr{margin:5px 0}table th{font-weight:400}table thead th{font-weight:700;background:#eee}'// &
   '#eoy table td:after{content:"%"}#eoy table td:first-of-type:after,#eoy table td:last-of-type:'// &
   'after,#eoy table td:nth-of-type(4):after{content:""}#eoy table th{text-align:right}#eoy table '// &
   'th:first-of-type{text-align:left}#eoy table td:after{content:"%"}#eoy table td:first-of-type:'// &
   'after,#eoy table td:last-of-type:after{content:""}#ddinfo table td:nth-of-type(3):after{content:'// &
   '"%"}#ddinfo table th{text-align:right}#ddinfo table td:first-of-type,#ddinfo table td:nth-of-'// &
   'type(2),#ddinfo table th:first-of-type,#ddinfo table th:nth-of-type(2){text-align:left}#ddinfo '// &
   'table td:nth-of-type(3):after{content:"%"}table.monthly td,table.monthly th{padding:3px 2px;'// &
   'font-size:11px}'//nl// &
   '    @media print{hr{margin:25px 0}body{margin:0}.container{max-width:100%;margin:0}#left{'// &
   'width:55%;margin:0}#right{margin:0;width:45%}}'//nl// &
   '    </style>'//nl//'</head>'//nl//nl//'<body>'//nl//nl
end function header_html

end module qs_reports
