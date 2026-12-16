!> Monte Carlo of quantstats (quantstats._montecarlo): paths of cumulative returns
!> from random reorderings of the returns (the first path keeps their order), with
!> statistics of the terminal returns and of the maximum drawdowns. Reorderings use
!> Fortran's random numbers (seeded with seed), not numpy's.
module qs_montecarlo
use qs_utils
implicit none
private
public :: montecarlo_result, montecarlo, summary_stats

type :: montecarlo_result
   real(kind=dp), allocatable :: data(:, :)       !< cumulative return paths (periods, sims)
   real(kind=dp), allocatable :: maxdd_values(:)  !< the maximum drawdown of each path
   real(kind=dp) :: bust = 0, goal = 0
   logical :: has_bust = .false., has_goal = .false.
contains
   procedure :: terminal_stats => mc_terminal_stats
   procedure :: maxdd_stats => mc_maxdd_stats
   procedure :: bust_probability => mc_bust_probability
   procedure :: goal_probability => mc_goal_probability
   procedure :: percentile => mc_percentile
end type montecarlo_result

contains

!> sims paths of the returns (prepared) in random orders
function montecarlo(s, sims, bust, goal, seed) result(mc)
type(tseries), intent(in) :: s
integer, intent(in), optional :: sims, seed
real(kind=dp), intent(in), optional :: bust, goal
type(montecarlo_result) :: mc
type(tseries) :: r
real(kind=dp), allocatable :: v(:), w(:)
integer, allocatable :: state(:)
integer :: n, ns, i, j, k, ssize
real(kind=dp) :: u, t, peak, cum
ns = 1000
if (present(sims)) ns = sims
r = prepare_returns(s)
v = pack(r%values, .not. is_nan(r%values))
n = size(v)
if (present(seed)) then
   call random_seed(size=ssize)
   allocate (state(ssize))
   state = seed + 37*[(i, i=1, ssize)]
   call random_seed(put=state)
end if
allocate (mc%data(n, ns), mc%maxdd_values(ns))
do j = 1, ns
   w = v
   if (j > 1) then
      do i = n, 2, -1
         call random_number(u)
         k = 1 + int(u*i)
         t = w(i); w(i) = w(k); w(k) = t
      end do
   end if
   cum = 1
   peak = 1
   mc%maxdd_values(j) = 0
   do i = 1, n
      cum = cum*(1 + w(i))
      mc%data(i, j) = cum - 1
      if (i == 1) peak = cum
      peak = max(peak, cum)
      mc%maxdd_values(j) = min(mc%maxdd_values(j), (cum - peak)/peak)
   end do
end do
if (present(bust)) then
   mc%bust = bust
   mc%has_bust = .true.
end if
if (present(goal)) then
   mc%goal = goal
   mc%has_goal = .true.
end if
end function montecarlo

!> min, max, mean, median, std, 5th, 25th, 75th and 95th percentiles of x
function summary_stats(x) result(st)
real(kind=dp), intent(in) :: x(:)
real(kind=dp) :: st(9)
st = [minval(x), maxval(x), sum(x)/size(x), quantile(x, 0.5_dp), nan_std(x), quantile(x, 0.05_dp), &
   quantile(x, 0.25_dp), quantile(x, 0.75_dp), quantile(x, 0.95_dp)]
end function summary_stats

!> summary_stats of the terminal returns
function mc_terminal_stats(self) result(st)
class(montecarlo_result), intent(in) :: self
real(kind=dp) :: st(9)
st = summary_stats(self%data(size(self%data, 1), :))
end function mc_terminal_stats

!> summary_stats of the maximum drawdowns
function mc_maxdd_stats(self) result(st)
class(montecarlo_result), intent(in) :: self
real(kind=dp) :: st(9)
st = summary_stats(self%maxdd_values)
end function mc_maxdd_stats

real(kind=dp) function mc_bust_probability(self) result(p)
class(montecarlo_result), intent(in) :: self
p = nan()
if (self%has_bust) p = real(count(self%maxdd_values <= self%bust), dp)/size(self%maxdd_values)
end function mc_bust_probability

real(kind=dp) function mc_goal_probability(self) result(p)
class(montecarlo_result), intent(in) :: self
p = nan()
if (self%has_goal) p = real(count(self%data(size(self%data, 1), :) >= self%goal), dp)/size(self%data, 2)
end function mc_goal_probability

!> the q-th percentile (0..100) of the paths at each period
function mc_percentile(self, q) result(p)
class(montecarlo_result), intent(in) :: self
real(kind=dp), intent(in) :: q
real(kind=dp) :: p(size(self%data, 1))
integer :: i
do i = 1, size(p)
   p(i) = quantile(self%data(i, :), q/100)
end do
end function mc_percentile

end module qs_montecarlo
