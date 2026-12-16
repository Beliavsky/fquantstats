!> A tearsheet of AAPL against MSFT (daily prices, 2004-2014): the metrics table on
!> screen, an HTML tearsheet and CSV files
program xqs
use quantstats
use ffn, only: read_series_table, label_len
implicit none
character(len=label_len), allocatable :: names(:)
type(tseries), allocatable :: px(:)
type(metrics_table) :: t
integer :: i
call read_series_table('data/test_data.csv', names, px)
! prices are converted to returns, as quantstats does
t = metrics(prepare_returns(px(1)), prepare_returns(px(2)), rf=0.02_dp, mode='full', &
   strategy_title='AAPL', benchmark_title='MSFT')
write (*, '(a28,2a14)') 'Metric', (trim(t%columns(i)), i=1, 2)
do i = 1, size(t%labels)
   write (*, '(a28,2a14)') t%labels(i), t%values(i, 1), t%values(i, 2)
end do
call write_tearsheet('tearsheet.html', px(1), px(2), rf=0.02_dp, title='AAPL vs MSFT', &
   strategy_title='AAPL', benchmark_title='MSFT')
call write_metrics_csv('metrics.csv', t)
call write_monthly_returns_csv('monthly_returns.csv', prepare_returns(px(1)))
call write_drawdowns_csv('drawdowns.csv', prepare_returns(px(1)))
write (*, '(/,a)') 'wrote tearsheet.html, metrics.csv, monthly_returns.csv and drawdowns.csv'
end program xqs
