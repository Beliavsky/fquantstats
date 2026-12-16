!> Time the full metrics table of a strategy against a benchmark (10 years of
!> daily returns)
program xbench
use quantstats
use ffn, only: read_series_table, label_len
implicit none
character(len=label_len), allocatable :: names(:)
type(tseries), allocatable :: px(:)
type(tseries) :: a, b
type(metrics_table) :: t
integer, parameter :: nrep = 20
integer :: k
integer(kind=8) :: t0, t1, rate
call read_series_table('data/test_data.csv', names, px)
a = prepare_returns(px(1))
b = prepare_returns(px(2))
call system_clock(t0, rate)
do k = 1, nrep
   t = metrics(a, b, rf=0.02_dp, mode='full')
end do
call system_clock(t1)
write (*, '(a,f8.4,a,i0,a)') 'full metrics table with a benchmark:', real(t1 - t0, kind(1.0d0))/rate/nrep, &
   ' s (', size(t%labels), ' rows)'
end program xbench
