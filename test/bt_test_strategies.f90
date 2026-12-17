!> The strategies of backtesting.py's tests (test/_test.py), for test_backtesting.
!> Python's coroutine strategies become strategies with a step counter.
module bt_test_strategies
use backtesting
implicit none
private
public :: sc_strategy, comm_strategy, assertive, gh521, toc_coro, sl_before_tp, stop_entry_tp, &
   sltp_values, gapped, same_day, stop_between, close_portion, stop_limit, order_tag, hedging_coro, &
   exclusive_coro, multiple_close, needsize, cancel_strategy, last_iter, signal_test, &
   trailing_test, the_day

integer(int64), save :: the_day = 0

!> a strategy without indicators (the tests' _S)
type, abstract, extends(strategy_t) :: s_base
contains
   procedure :: init => noop_init
end type s_base

!> buy, then close, then nothing (test_spread_commission)
type, extends(s_base) :: sc_strategy
   logical :: done = .false.
contains
   procedure :: next => sc_next
end type sc_strategy

type, extends(s_base) :: comm_strategy
contains
   procedure :: next => comm_next
end type comm_strategy

type, extends(strategy_t) :: assertive
   integer :: sma = 0
contains
   procedure :: init => assertive_init
   procedure :: next => assertive_next
end type assertive

type, extends(s_base) :: gh521
contains
   procedure :: next => gh521_next
end type gh521

type, extends(s_base) :: toc_coro
   integer :: step = 0
contains
   procedure :: next => toc_next
end type toc_coro

type, extends(s_base) :: sl_before_tp
contains
   procedure :: next => sl_before_tp_next
end type sl_before_tp

type, extends(s_base) :: stop_entry_tp
contains
   procedure :: next => stop_entry_tp_next
end type stop_entry_tp

type, extends(s_base) :: sltp_values
   logical :: done = .false.
contains
   procedure :: next => sltp_values_next
end type sltp_values

type, extends(s_base) :: gapped
contains
   procedure :: next => gapped_next
end type gapped

!> buy on the_day with sl 720 (and stop 758 if use_stop)
type, extends(s_base) :: same_day
   logical :: use_stop = .false.
contains
   procedure :: next => same_day_next
end type same_day

type, extends(s_base) :: stop_between
contains
   procedure :: next => stop_between_next
end type stop_between

type, extends(strategy_t) :: close_portion
   integer :: sma1 = 0, sma2 = 0
contains
   procedure :: init => close_portion_init
   procedure :: next => close_portion_next
end type close_portion

type, extends(s_base) :: stop_limit
   integer :: step = 0
contains
   procedure :: next => stop_limit_next
end type stop_limit

type, extends(s_base) :: order_tag
   integer :: step = 0
contains
   procedure :: next => order_tag_next
end type order_tag

type, extends(s_base) :: hedging_coro
   integer :: step = 0
contains
   procedure :: next => hedging_next
end type hedging_coro

type, extends(s_base) :: exclusive_coro
   integer :: step = 0
contains
   procedure :: next => exclusive_next
end type exclusive_coro

type, extends(s_base) :: multiple_close
   integer :: step = 0
contains
   procedure :: next => multiple_close_next
end type multiple_close

type, extends(s_base) :: needsize
   integer :: step = 0
contains
   procedure :: next => needsize_next
end type needsize

type, extends(s_base) :: cancel_strategy
contains
   procedure :: next => cancel_next
end type cancel_strategy

type, extends(s_base) :: last_iter
contains
   procedure :: next => last_iter_next
end type last_iter

type, extends(signal_strategy) :: signal_test
contains
   procedure :: init => signal_test_init
end type signal_test

type, extends(trailing_strategy) :: trailing_test
   integer :: sma = 0
contains
   procedure :: init => trailing_test_init
   procedure :: next => trailing_test_next
end type trailing_test

contains

subroutine noop_init(self)
class(s_base), intent(inout) :: self
if (.false.) print *, self%n
end subroutine noop_init

subroutine sc_next(self)
class(sc_strategy), intent(inout) :: self
if (self%done) return
if (self%position_size() == 0) then
   call self%buy()
else
   call self%position_close()
   self%done = .true.
end if
end subroutine sc_next

subroutine comm_next(self)
class(comm_strategy), intent(inout) :: self
if (self%n == 2) call self%buy(size=100.0_dp, tp=3.0_dp)
end subroutine comm_next

subroutine assertive_init(self)
class(assertive), intent(inout) :: self
real(kind=dp), allocatable :: two(:, :), r(:)
integer :: k
self%sma = self%I(sma(self%data%close, 10), name='SMA(C,10)')
allocate (two(2, self%data%n()))
two(1, :) = self%data%open
two(2, :) = self%data%close
k = self%I(two, name='?')
r = resample_apply(self%data%index, self%data%close, 'W', sma_func, [3.0_dp])
k = self%I(r, name='SMA(C[W],3)', warmup=.false.)
r = resample_apply(self%data%index, self%indicators(self%sma)%values(1, :), 'W', sma_func, [3.0_dp])
k = self%I(r, name='SMA(SMA(C,10)[W],3)', warmup=.false.)
end subroutine assertive_init

subroutine assertive_next(self)
class(assertive), intent(inout) :: self
integer, allocatable :: o(:), t(:)
integer :: k
real(kind=dp) :: price
type(trade_t) :: tr
if (crossover(self%indicators(self%sma)%values(1, :self%n), self%data%close(:self%n))) then
   o = self%orders()
   do k = 1, size(o)
      if (.not. self%is_contingent(o(k))) call self%cancel(o(k))
   end do
   price = self%close()
   call self%sell(size=0.21_dp, limit=price, stop=price, sl=1.05_dp*price, tp=0.9_dp*price)
else if (self%position_size() /= 0) then
   t = self%trades()
   tr = self%trade(t(1))
   if (self%time() - self%data%index(tr%entry_bar + 1) > 3*86400) then
      call self%position_close(0.5_dp)
      call self%position_close(0.5_dp)
      call self%position_close(0.5_dp)
      call self%position_close()
      call self%position_close()
   end if
end if
end subroutine assertive_next

subroutine gh521_next(self)
class(gh521), intent(inout) :: self
if (self%close() == 100) call self%buy(size=1.0_dp, sl=90.0_dp)
end subroutine gh521_next

subroutine toc_next(self)
class(toc_coro), intent(inout) :: self
integer, allocatable :: t(:)
self%step = self%step + 1
select case (self%step)
case (1)
   call self%buy(size=1.0_dp, sl=90.0_dp)
   call self%buy(size=1.0_dp, sl=80.0_dp)
case (2)
   t = self%trades()
   call self%trade_close(t(1))
end select
end subroutine toc_next

subroutine sl_before_tp_next(self)
class(sl_before_tp), intent(inout) :: self
integer, allocatable :: t(:)
if (self%n == 4) call self%buy()
if (self%n == 5) then
   t = self%trades()
   call self%set_sl(t(1), 105.0_dp)
   call self%set_tp(t(1), 107.9_dp)
end if
end subroutine sl_before_tp_next

subroutine stop_entry_tp_next(self)
class(stop_entry_tp), intent(inout) :: self
if (self%n == 3) call self%sell(stop=108.0_dp, tp=105.0_dp, sl=113.0_dp)
end subroutine stop_entry_tp_next

subroutine sltp_values_next(self)
class(sltp_values), intent(inout) :: self
if (self%done) return
self%done = .true.
call self%buy(size=1.0_dp, tp=111.0_dp)
call self%buy(size=1.0_dp, sl=99.0_dp)
end subroutine sltp_values_next

subroutine gapped_next(self)
class(gapped), intent(inout) :: self
if (self%n == 9) call self%buy(size=1.0_dp, sl=99.5_dp)
end subroutine gapped_next

subroutine same_day_next(self)
class(same_day), intent(inout) :: self
if (self%time() == the_day) then
   if (self%use_stop) then
      call self%buy(stop=758.0_dp, sl=720.0_dp)
   else
      call self%buy(sl=720.0_dp)
   end if
end if
end subroutine same_day_next

subroutine stop_between_next(self)
class(stop_between), intent(inout) :: self
if (self%time() == days_from_civil(2004, 9, 9)*86400) &
   call self%buy(stop=104.0_dp, sl=103.0_dp, tp=110.0_dp)
end subroutine stop_between_next

subroutine close_portion_init(self)
class(close_portion), intent(inout) :: self
self%sma1 = self%I(sma(self%data%close, 10), name='SMA(C,10)')
self%sma2 = self%I(sma(self%data%close, 20), name='SMA(C,20)')
end subroutine close_portion_init

subroutine close_portion_next(self)
class(close_portion), intent(inout) :: self
if (self%position_size() == 0 .and. self%crossover(self%sma1, self%sma2)) call self%buy(size=10.0_dp)
if (self%position_size() /= 0 .and. self%crossover(self%sma2, self%sma1)) &
   call self%position_close(0.5_dp)
end subroutine close_portion_next

subroutine stop_limit_next(self)
class(stop_limit), intent(inout) :: self
self%step = self%step + 1
if (self%step == 1) then
   call self%buy(stop=112.0_dp, limit=113.0_dp, size=1.0_dp)
   call self%sell(stop=107.0_dp, limit=105.0_dp, size=1.0_dp)
end if
end subroutine stop_limit_next

subroutine order_tag_next(self)
class(order_tag), intent(inout) :: self
self%step = self%step + 1
select case (self%step)
case (1); call self%buy(size=2.0_dp, tag='1')
case (2); call self%sell(size=1.0_dp, tag='s')
case (3); call self%sell(size=1.0_dp)
case (4); call self%buy(tag='2')
case (5); call self%position_close()
end select
end subroutine order_tag_next

subroutine hedging_next(self)
class(hedging_coro), intent(inout) :: self
self%step = self%step + 1
select case (self%step)
case (1); call self%buy(size=2.0_dp)
case (2); call self%sell(size=1.0_dp)
end select
end subroutine hedging_next

subroutine exclusive_next(self)
class(exclusive_coro), intent(inout) :: self
self%step = self%step + 1
select case (self%step)
case (1); call self%buy(size=2.0_dp)
case (2); call self%sell(size=3.0_dp)
end select
end subroutine exclusive_next

subroutine multiple_close_next(self)
class(multiple_close), intent(inout) :: self
integer, allocatable :: t(:)
self%step = self%step + 1
select case (self%step)
case (1)
   call self%buy()
case (2)
   t = self%trades()
   call self%trade_close(t(size(t)), 1.0_dp)
   call self%trade_close(t(size(t)), 0.1_dp)
end select
end subroutine multiple_close_next

subroutine needsize_next(self)
class(needsize), intent(inout) :: self
self%step = self%step + 1
select case (self%step)
case (1)
   call self%buy(size=1.0_dp)
   call self%buy(size=1.0_dp)
case (2)
   if (self%position_size() /= 0) call self%sell(size=1.0_dp)
end select
end subroutine needsize_next

subroutine cancel_next(self)
class(cancel_strategy), intent(inout) :: self
integer, allocatable :: o(:)
integer :: k
call self%buy(sl=1.0_dp, tp=1.0e3_dp)
if (self%position_size() /= 0) then
   call self%position_close()
   o = self%orders()
   do k = 1, size(o)
      call self%cancel(o(k))
   end do
end if
end subroutine cancel_next

subroutine last_iter_next(self)
class(last_iter), intent(inout) :: self
if (self%position_size() == 0) then
   call self%buy()
else if (self%n == 20) then
   call self%position_close()
end if
end subroutine last_iter_next

subroutine signal_test_init(self)
class(signal_test), intent(inout) :: self
real(kind=dp), allocatable :: m(:)
m = rolling_mean(self%data%close, 10)
call self%set_signal(merge(1.0_dp, 0.0_dp, self%data%close > m), &
   merge(1.0_dp, 0.0_dp, self%data%close < m))
end subroutine signal_test_init

subroutine trailing_test_init(self)
class(trailing_test), intent(inout) :: self
call self%trailing_strategy%init()
call self%set_atr_periods(40)
call self%set_trailing_pct(0.1_dp)
call self%set_trailing_sl(3.0_dp)
self%sma = self%I(rolling_mean(self%data%close, 10), name='?')
end subroutine trailing_test_init

subroutine trailing_test_next(self)
class(trailing_test), intent(inout) :: self
call self%trailing_strategy%next()
if (self%position_size() == 0 .and. self%close() > self%ind(self%sma)) call self%buy()
end subroutine trailing_test_next

end module bt_test_strategies
