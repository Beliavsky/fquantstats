!> fquantstats compared with quantstats (test/reference.txt and test/expected/,
!> written by tools/make_reference.py)
program test_quantstats
use quantstats
use ffn, only: read_series_table, label_len
use qs_test_utils
implicit none
character(len=label_len), allocatable :: names(:)
type(tseries), allocatable :: px(:)
type(tseries) :: r(3), a, b, b2, dd, ser, beta, alpha
type(drawdown_info) :: info
type(metrics_table) :: t
type(montecarlo_result) :: mc
real(kind=dp) :: st(9)
real(kind=dp), allocatable :: table(:, :)
integer, allocatable :: years(:)
character(len=4), parameter :: tick(3) = ['AAPL', 'MSFT', 'C   ']
real(kind=dp), parameter :: rf = 0.02_dp
real(kind=dp) :: gb, ga
character(len=:), allocatable :: p
integer :: k, i

call load_reference()
call read_series_table('data/test_data.csv', names, px)
do k = 1, 3
   r(k)%dates = px(k)%dates(2:)
   r(k)%values = px(k)%values(2:)/px(k)%values(:size(px(k)%values) - 1) - 1
end do

do k = 1, 3
   p = trim(tick(k))//'.'
   associate (x => r(k))
      call check(p//'comp', [comp_s(x)])
      call check(p//'exposure', [exposure(x)])
      call check(p//'win_rate', [win_rate(x)])
      call check(p//'win_rate_m', [win_rate(x, period_monthly)])
      call check(p//'avg_return', [avg_return(x)])
      call check(p//'avg_win', [avg_win(x)])
      call check(p//'avg_loss', [avg_loss(x)])
      call check(p//'volatility', [volatility(x)])
      call check(p//'sharpe', [sharpe(x)])
      call check(p//'sharpe_rf', [sharpe(x, rf)])
      call check(p//'smart_sharpe', [smart_sharpe(x)])
      call check(p//'sortino', [sortino(x, rf)])
      call check(p//'smart_sortino', [smart_sortino(x)])
      call check(p//'adjusted_sortino', [adjusted_sortino(x)])
      call check(p//'psr', [probabilistic_sharpe_ratio(x)])
      call check(p//'psor', [probabilistic_sortino_ratio(x)])
      call check(p//'omega', [omega(x, rf)])
      call check(p//'gain_to_pain', [gain_to_pain_ratio(x)])
      call check(p//'gain_to_pain_m', [gain_to_pain_ratio(x, .true.)])
      call check(p//'cagr', [cagr(x)])
      call check(p//'cagr_sum', [cagr(x, compounded=.false., periods=365)])
      call check(p//'rar', [rar(x, rf)])
      call check(p//'skew', [skew(x)])
      call check(p//'kurtosis', [kurtosis(x)])
      call check(p//'calmar', [calmar(x)])
      call check(p//'ulcer_index', [ulcer_index(x)])
      call check(p//'upi', [ulcer_performance_index(x)])
      call check(p//'serenity', [serenity_index(x)])
      call check(p//'risk_of_ruin', [risk_of_ruin(x)], atol=1.0e-300_dp)
      call check(p//'var', [value_at_risk(x)])
      call check(p//'cvar', [conditional_value_at_risk(x)])
      call check(p//'cvar_hist', [conditional_value_at_risk(x, method='historical')])
      call check(p//'tail_ratio', [tail_ratio(x)])
      call check(p//'payoff_ratio', [payoff_ratio(x)])
      call check(p//'profit_ratio', [profit_ratio(x)])
      call check(p//'profit_factor', [profit_factor(x)])
      call check(p//'cpc_index', [cpc_index(x)])
      call check(p//'common_sense_ratio', [common_sense_ratio(x)])
      call check(p//'outlier_win_ratio', [outlier_win_ratio(x)])
      call check(p//'outlier_loss_ratio', [outlier_loss_ratio(x)])
      call check(p//'recovery_factor', [recovery_factor(x)])
      call check(p//'risk_return_ratio', [risk_return_ratio(x)])
      call check(p//'max_drawdown', [max_drawdown(x)])
      call check(p//'max_drawdown_prices', [max_drawdown(px(k))])
      call check(p//'kelly', [kelly_criterion(x)])
      call check(p//'expected_return', [expected_return(x)])
      call check(p//'expected_return_m', [expected_return(x, period_monthly)])
      call check(p//'expected_return_y', [expected_return(x, period_yearly)])
      call check(p//'best_m', [best(x, period_monthly)])
      call check(p//'worst_y', [worst(x, period_yearly)])
      call check(p//'consecutive_wins', [real(consecutive_wins(x), dp)])
      call check(p//'consecutive_losses', [real(consecutive_losses(x), dp)])
      call check(p//'autocorr_penalty', [autocorr_penalty(x)])
      dd = to_drawdown_series(x)
      call check(p//'drawdown', dd%values)
      ser = rolling_volatility(x)
      call check(p//'rolling_volatility', ser%values)
      ser = rolling_sharpe(x)
      call check(p//'rolling_sharpe', ser%values, atol=1.0e-9_dp, rtol=1.0e-8_dp)
      ser = rolling_sortino(x)
      call check(p//'rolling_sortino', ser%values, atol=1.0e-9_dp, rtol=1.0e-8_dp)
      call monthly_returns(x, table, years)
      call check(p//'monthly_returns', reshape(transpose(table), [size(table)]))
      info = drawdown_details(dd)
      call check(p//'dd.days', real(info%days, dp))
      call check(p//'dd.max', info%max_drawdown)
      call check(p//'dd.max99', info%max_drawdown_99)
   end associate
end do

a = r(1)
b = r(2)
call greeks(a, b, gb, ga)
call check('AAPL.MSFT.greeks', [gb, ga])
call check('AAPL.MSFT.r_squared', [r_squared(a, b)])
call check('AAPL.MSFT.information_ratio', [information_ratio(a, b)])
call check('AAPL.MSFT.treynor', [treynor_ratio(a, b, rf=rf)])
call rolling_greeks(a, b, beta, alpha)
call check('AAPL.MSFT.rolling_beta', beta%values, atol=1.0e-9_dp, rtol=1.0e-8_dp)
call check('AAPL.MSFT.rolling_alpha', alpha%values, atol=1.0e-9_dp, rtol=1.0e-8_dp)
b2%dates = b%dates(1::2)
b2%values = b%values(1::2)
call check('AAPL.MSFT2.r_squared', [r_squared(a, b2)])

! Monte Carlo
mc = montecarlo(r(1), sims=500, seed=0)
st = mc%terminal_stats()
call check('mc.terminal', st([1, 2, 3]), atol=1.0e-9_dp, rtol=1.0e-12_dp)
call check('mc.maxdd_original', [mc%maxdd_values(1)])
st = mc%maxdd_stats()
call check('mc.maxdd_stats', [st(3), st(4), st(5)], atol=0.0_dp, rtol=0.05_dp)

! the tearsheet's tables
t = metrics(a, rf=rf, mode='full')
call write_table('build/metrics_solo.txt', t)
call check_text_file('metrics_solo.txt', 'build/metrics_solo.txt', 'test/expected/metrics_solo.txt')
t = metrics(a, b, rf, 'full')
call write_table('build/metrics_bench.txt', t)
call check_text_file('metrics_bench.txt', 'build/metrics_bench.txt', 'test/expected/metrics_bench.txt')

! the HTML tables of the tearsheet
t = metrics(a, rf=rf, mode='full')
call write_text('build/metrics_solo.html', metrics_html(t))
call check_text_file('metrics_solo.html', 'build/metrics_solo.html', 'test/expected/metrics_solo.html')
t = metrics(a, b, rf, 'full')
call write_text('build/metrics_bench.html', metrics_html(t))
call check_text_file('metrics_bench.html', 'build/metrics_bench.html', 'test/expected/metrics_bench.html')
call write_text('build/eoy_solo.html', eoy_table_html(a))
call check_text_file('eoy_solo.html', 'build/eoy_solo.html', 'test/expected/eoy_solo.html')
call write_text('build/eoy_bench.html', eoy_table_html(a, b))
call check_text_file('eoy_bench.html', 'build/eoy_bench.html', 'test/expected/eoy_bench.html')
call write_text('build/dd_solo.html', drawdowns_table_html(a))
call check_text_file('dd_solo.html', 'build/dd_solo.html', 'test/expected/dd_solo.html')
call check_text_file('dd_bench.html', 'build/dd_solo.html', 'test/expected/dd_bench.html')
call write_tearsheet('build/tearsheet.html', px(1), px(2), rf, strategy_title='AAPL', &
   benchmark_title='MSFT')
call check_true('tearsheet written', .true.)

call finish_tests()

contains

subroutine write_text(path, text)
character(len=*), intent(in) :: path, text
integer :: u
open (newunit=u, file=path, status='replace', action='write', access='stream', form='unformatted')
write (u) text//new_line('a')
close (u)
end subroutine write_text


!> the table as label|value|value lines
subroutine write_table(path, tab)
character(len=*), intent(in) :: path
type(metrics_table), intent(in) :: tab
integer :: u, j
open (newunit=u, file=path, status='replace', action='write', encoding='UTF-8')
do i = 1, size(tab%labels)
   write (u, '(a)', advance='no') trim(tab%labels(i))
   do j = 1, size(tab%columns)
      write (u, '(a)', advance='no') '|'//trim(tab%values(i, j))
   end do
   write (u, '(a)') ''
end do
close (u)
end subroutine write_table

end program test_quantstats
