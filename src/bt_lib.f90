!> Composable strategies and utilities (backtesting.py's lib module): crossover
!> tests, quantiles, resampling to other time frames, statistics of a subset of
!> trades, random OHLC data, SignalStrategy, TrailingStrategy and running a
!> strategy on several data sets (MultiBacktest).
module bt_lib
use bt_util
use bt_stats
use bt_core
use sklearn_legacy_rng, only: legacy_random_state
implicit none
private
public :: crossover, cross, barssince, quantile, quantile_rank, resample, resample_apply, &
   resample_ohlc, series_func, sma_func, lib_compute_stats, ohlc_generator, random_ohlc_data, &
   signal_strategy, trailing_strategy, multi_run

interface crossover
   module procedure crossover_aa, crossover_as, crossover_sa
end interface crossover

interface cross
   module procedure cross_aa, cross_as
end interface cross

abstract interface
   !> an indicator function of a series and parameters args (for resample_apply)
   function series_func(x, args) result(y)
      import :: dp
      real(kind=dp), intent(in) :: x(:), args(:)
      real(kind=dp), allocatable :: y(:)
   end function series_func
end interface

!> a generator of random OHLC data like example data (random_ohlc_data)
type :: ohlc_generator
   type(ohlc_data) :: data
   real(kind=dp) :: frac = 1
   integer :: seed = 0
   logical :: has_seed = .false.
   type(legacy_random_state) :: rng
contains
   procedure :: next => generator_next
end type ohlc_generator

!> a strategy trading on entry and exit signals (SignalStrategy): call set_signal
!> in init, and the parent's next (call self%signal_strategy%next()) in next if
!> you override it
type, extends(strategy_t) :: signal_strategy
   integer :: entry_ind = 0, exit_ind = 0
contains
   procedure :: init => signal_init
   procedure :: set_signal => signal_set_signal
   procedure :: next => signal_next
end type signal_strategy

!> a strategy with a trailing stop-loss some multiple of the average true range
!> away from the price (TrailingStrategy): call self%trailing_strategy%init() and
!> self%trailing_strategy%next() in your init and next
type, extends(strategy_t) :: trailing_strategy
   real(kind=dp) :: n_atr = 6
   real(kind=dp), allocatable :: atr(:)
contains
   procedure :: init => trailing_init
   procedure :: next => trailing_next
   procedure :: set_atr_periods => trailing_set_atr_periods
   procedure :: set_trailing_sl => trailing_set_trailing_sl
   procedure :: set_trailing_pct => trailing_set_trailing_pct
end type trailing_strategy

contains

! ---------------------------------------------------------------- crossovers

!> true if series1 just crossed over (above) series2: series1(n-1) < series2(n-1)
!> and series1(n) > series2(n) for the last values
logical function crossover_aa(series1, series2) result(c)
real(kind=dp), intent(in) :: series1(:), series2(:)
integer :: n1, n2
n1 = size(series1)
n2 = size(series2)
c = .false.
if (n1 < 2 .or. n2 < 2) return
c = series1(n1 - 1) < series2(n2 - 1) .and. series1(n1) > series2(n2)
end function crossover_aa

logical function crossover_as(series1, value) result(c)
real(kind=dp), intent(in) :: series1(:), value
c = crossover_aa(series1, [value, value])
end function crossover_as

logical function crossover_sa(value, series2) result(c)
real(kind=dp), intent(in) :: value, series2(:)
c = crossover_aa([value, value], series2)
end function crossover_sa

!> true if the series just crossed (above or below) each other
logical function cross_aa(series1, series2) result(c)
real(kind=dp), intent(in) :: series1(:), series2(:)
c = crossover_aa(series1, series2) .or. crossover_aa(series2, series1)
end function cross_aa

logical function cross_as(series1, value) result(c)
real(kind=dp), intent(in) :: series1(:), value
c = cross_aa(series1, [value, value])
end function cross_as

!> the number of bars since condition was last true, or default (infinity) if never
real(kind=dp) function barssince(condition, default) result(b)
logical, intent(in) :: condition(:)
real(kind=dp), intent(in), optional :: default
integer :: k
b = pos_inf()
if (present(default)) b = default
do k = size(condition), 1, -1
   if (condition(k)) then
      b = size(condition) - k
      return
   end if
end do
end function barssince

!> the value at quantile q (0 to 1) of the non-NaN values (np.nanpercentile)
real(kind=dp) function quantile(series, q) result(v)
real(kind=dp), intent(in) :: series(:), q
real(kind=dp), allocatable :: x(:)
real(kind=dp) :: h, t
integer :: n, i, j, lo
if (.not. (0 <= q .and. q <= 1)) call bt_error('quantile must be within [0, 1]')
x = pack(series, .not. is_nan(series))
n = size(x)
if (n == 0) then
   v = nan()
   return
end if
do i = 2, n
   t = x(i)
   j = i - 1
   do while (j >= 1)
      if (x(j) <= t) exit
      x(j + 1) = x(j)
      j = j - 1
   end do
   x(j + 1) = t
end do
h = (n - 1)*q
lo = floor(h)
if (lo >= n - 1) then
   v = x(n)
else
   v = x(lo + 1) + (h - lo)*(x(lo + 2) - x(lo + 1))
end if
end function quantile

!> the quantile rank of the last value of series among the former values
real(kind=dp) function quantile_rank(series) result(v)
real(kind=dp), intent(in) :: series(:)
integer :: n
n = size(series)
if (n == 0) then
   v = nan()
else if (n == 1) then
   v = nan()
else
   v = real(count(series(:n - 1) < series(n)), dp)/(n - 1)
end if
end function quantile_rank

! ---------------------------------------------------------------- resampling

!> the label (bin end, pandas' label='right') of each time for a resampling rule:
!> [k]D, [k]h, [k]min, [k]s (bins from midnight of the first day), W (weeks
!> ending Sunday), ME (months) or YE (years)
subroutine rule_labels(index, rule, labels)
integer(int64), intent(in) :: index(:)
character(len=*), intent(in) :: rule
integer(int64), intent(out) :: labels(size(index))
integer :: k, mult, ios, p, y, m, d
character(len=:), allocatable :: unit
integer(int64) :: f, origin, days, bin
p = verify(rule, '0123456789')
mult = 1
if (p > 1) then
   read (rule(1:p - 1), *, iostat=ios) mult
end if
unit = rule(p:)
f = 0
select case (unit)
case ('D'); f = 86400
case ('h', 'H'); f = 3600
case ('min', 'T'); f = 60
case ('s', 'S'); f = 1
case ('W', 'W-SUN', 'ME', 'M', 'YE', 'Y', 'A')
   if (mult /= 1) call bt_error('resample: only rule '//unit//' without a multiple')
case default
   call bt_error('resample: unsupported rule '//rule)
end select
if (f > 0) then
   f = f*mult
   origin = floor(real(index(1), dp)/86400)*86400_int64
   do k = 1, size(index)
      bin = floor(real(index(k) - origin, dp)/f)
      labels(k) = origin + (bin + 1)*f
   end do
   return
end if
do k = 1, size(index)
   days = floor(real(index(k), dp)/86400)
   select case (unit)
   case ('W', 'W-SUN')
      labels(k) = (days + (6 - modulo(days + 3, 7_int64)))*86400
   case ('ME', 'M')
      call civil_from_days(days, y, m, d)
      if (m == 12) then
         labels(k) = (days_from_civil(y + 1, 1, 1) - 1)*86400
      else
         labels(k) = (days_from_civil(y, m + 1, 1) - 1)*86400
      end if
   case default
      call civil_from_days(days, y, m, d)
      labels(k) = (days_from_civil(y + 1, 1, 1) - 1)*86400
   end select
end do
end subroutine rule_labels

!> values resampled to the time frame of rule (series.resample(rule,
!> label='right').agg(agg).dropna()): agg is first, last (default), max, min, sum
!> or mean, over the non-NaN values of each bin; empty bins are dropped
subroutine resample(index, values, rule, r_index, r_values, agg)
integer(int64), intent(in) :: index(:)
real(kind=dp), intent(in) :: values(:)
character(len=*), intent(in) :: rule
integer(int64), allocatable, intent(out) :: r_index(:)
real(kind=dp), allocatable, intent(out) :: r_values(:)
character(len=*), intent(in), optional :: agg
integer(int64) :: labels(size(index))
character(len=:), allocatable :: a
integer :: k, j1, j2
real(kind=dp), allocatable :: v(:)
real(kind=dp) :: x
a = 'last'
if (present(agg)) a = agg
call rule_labels(index, rule, labels)
allocate (r_index(0), r_values(0))
j1 = 1
do while (j1 <= size(index))
   j2 = j1
   do while (j2 < size(index))
      if (labels(j2 + 1) /= labels(j1)) exit
      j2 = j2 + 1
   end do
   v = pack(values(j1:j2), .not. is_nan(values(j1:j2)))
   select case (a)
   case ('sum')
      x = sum(v)
   case default
      if (size(v) == 0) then
         x = nan()
      else
         select case (a)
         case ('first'); x = v(1)
         case ('last'); x = v(size(v))
         case ('max'); x = maxval(v)
         case ('min'); x = minval(v)
         case ('mean'); x = sum(v)/size(v)
         case default
            call bt_error('resample: unsupported aggregation '//a)
         end select
      end if
   end select
   if (.not. is_nan(x)) then
      r_index = [r_index, labels(j1)]
      r_values = [r_values, x]
   end if
   j1 = j2 + 1
end do
end subroutine resample

!> OHLC data resampled to the time frame of rule (Open first, High max, Low min,
!> Close last, Volume sum), without empty bins
function resample_ohlc(data, rule) result(r)
type(ohlc_data), intent(in) :: data
character(len=*), intent(in) :: rule
type(ohlc_data) :: r
integer(int64), allocatable :: idx(:)
call resample(data%index, data%open, rule, r%index, r%open, 'first')
call resample(data%index, data%high, rule, idx, r%high, 'max')
call resample(data%index, data%low, rule, idx, r%low, 'min')
call resample(data%index, data%close, rule, idx, r%close, 'last')
call resample(data%index, data%volume, rule, idx, r%volume, 'sum')
r%volume = r%volume(1:size(r%close))
r%is_datetime = .true.
end function resample_ohlc

!> func (an indicator, with parameters args) applied to values resampled to the
!> time frame of rule, and taken back to the original times: each time gets the
!> value of the last resampled bin that ended at or before it (resample_apply;
!> declare the result with Strategy's I in init, as backtesting.py does)
function resample_apply(index, values, rule, func, args, agg) result(y)
integer(int64), intent(in) :: index(:)
real(kind=dp), intent(in) :: values(:)
character(len=*), intent(in) :: rule
procedure(series_func), optional :: func
real(kind=dp), intent(in), optional :: args(:)
character(len=*), intent(in), optional :: agg
real(kind=dp) :: y(size(index))
integer(int64), allocatable :: r_index(:)
real(kind=dp), allocatable :: r_values(:), f(:)
integer :: k, j
call resample(index, values, rule, r_index, r_values, agg)
if (present(func)) then
   if (present(args)) then
      f = func(r_values, args)
   else
      f = func(r_values, [real(kind=dp) ::])
   end if
else
   f = r_values
end if
y = nan()
j = 0
do k = 1, size(index)
   do while (j < size(r_index))
      if (r_index(j + 1) > index(k)) exit
      j = j + 1
   end do
   if (j > 0) y(k) = f(j)
end do
end function resample_apply

!> the simple moving average as a series_func: args(1) is the period
function sma_func(x, args) result(y)
real(kind=dp), intent(in) :: x(:), args(:)
real(kind=dp), allocatable :: y(:)
y = sma(x, nint(args(1)))
end function sma_func

! ---------------------------------------------------------------- statistics

!> the statistics of a backtest recomputed (lib.compute_stats), for the trades
!> where keep is true and the risk-free rate: the equity curve is then the
!> initial equity plus the profits of those trades from their entry
function lib_compute_stats(st, data, keep, risk_free_rate) result(s)
type(stats_t), intent(in) :: st
type(ohlc_data), intent(in) :: data
logical, intent(in), optional :: keep(:)
real(kind=dp), intent(in), optional :: risk_free_rate
type(stats_t) :: s
type(trades_table) :: t
real(kind=dp), allocatable :: equity(:)
real(kind=dp) :: rf
integer :: k
rf = 0
if (present(risk_free_rate)) rf = risk_free_rate
equity = st%equity
if (present(keep)) then
   t = st%trades%subset(keep)
   equity = st%equity(1)
   do k = 1, t%n()
      equity(t%entry_bar(k) + 1:) = equity(t%entry_bar(k) + 1:) + t%pnl(k)
   end do
else
   t = st%trades
end if
s = compute_stats(t, equity, data, st%warmup, rf, st%strategy, st%indicators, &
   has_commissions=.false.)
end function lib_compute_stats

! ---------------------------------------------------------------- random data

!> a generator of random OHLC data like data: rows in random order, shifted to
!> join up; with a seed (random_state) every draw is the same, as in
!> backtesting.py, which reseeds numpy's RandomState for each draw
function random_ohlc_data(data, frac, random_state) result(g)
type(ohlc_data), intent(in) :: data
real(kind=dp), intent(in), optional :: frac
integer, intent(in), optional :: random_state
type(ohlc_generator) :: g
integer :: clock
g%data = data
if (present(frac)) g%frac = frac
if (nint(g%frac*data%n()) /= data%n()) call bt_error('random_ohlc_data: frac must keep the '// &
   'number of rows (frac=1)')
if (present(random_state)) then
   g%seed = random_state
   g%has_seed = .true.
else
   call system_clock(clock)
   call g%rng%seed(modulo(clock, 2147483647))
end if
end function random_ohlc_data

!> the next random OHLC data
function generator_next(self) result(df)
class(ohlc_generator), intent(inout) :: self
type(ohlc_data) :: df
integer, allocatable :: perm(:)
real(kind=dp), allocatable :: padding(:), gaps(:), deltas(:)
integer :: n, i
n = self%data%n()
if (self%has_seed) call self%rng%seed(self%seed)
perm = permutation(self%rng, n)
df = self%data
df%open = self%data%open(perm)
df%high = self%data%high(perm)
df%low = self%data%low(perm)
df%close = self%data%close(perm)
df%volume = self%data%volume(perm)
if (allocated(self%data%extra_names)) df%extra = self%data%extra(perm, :)
! the shuffled gaps are realigned to their dates when added, so they are the
! original gaps (backtesting.py's pandas index alignment)
allocate (padding(n), gaps(n), deltas(n))
padding = nan()
gaps = nan()
do i = 1, n - 1
   padding(i) = df%close(i) - df%open(i + 1)
   gaps(i) = self%data%open(i + 1) - self%data%close(i)
end do
deltas(1) = 0
do i = 2, n
   deltas(i) = deltas(i - 1) + (padding(i - 1) + gaps(i - 1))
end do
df%open = df%open + deltas
df%high = df%high + deltas
df%low = df%low + deltas
df%close = df%close + deltas
end function generator_next

!> numpy's RandomState.permutation(n), from 1
function permutation(rng, n) result(p)
type(legacy_random_state), intent(inout) :: rng
integer, intent(in) :: n
integer, allocatable :: p(:)
integer :: i, j, t
p = [(i, i=1, n)]
do i = n - 1, 1, -1
   j = rng%integer_index(i + 1) - 1
   t = p(i + 1); p(i + 1) = p(j + 1); p(j + 1) = t
end do
end function permutation

! ---------------------------------------------------------------- strategies

!> set the entry signal (size of the order where nonzero: positive long, negative
!> short) and optionally the exit signal (portion of trades to close: positive for
!> long trades, negative for short)
subroutine signal_set_signal(self, entry_size, exit_portion)
class(signal_strategy), intent(inout) :: self
real(kind=dp), intent(in) :: entry_size(:)
real(kind=dp), intent(in), optional :: exit_portion(:)
real(kind=dp), allocatable :: v(:)
v = entry_size
where (v == 0) v = nan()
self%entry_ind = self%I(v, name='entry size', overlay=.false., scatter=.true.)
if (present(exit_portion)) then
   v = exit_portion
   where (v == 0) v = nan()
   self%exit_ind = self%I(v, name='exit portion', overlay=.false., scatter=.true.)
end if
end subroutine signal_set_signal

subroutine signal_init(self)
class(signal_strategy), intent(inout) :: self
if (.false.) print *, self%n
end subroutine signal_init

subroutine signal_next(self)
class(signal_strategy), intent(inout) :: self
real(kind=dp) :: exit_portion, entry_size
integer, allocatable :: t(:)
integer :: k
exit_portion = 0
if (self%exit_ind > 0) exit_portion = self%ind(self%exit_ind)
t = self%trades()
if (exit_portion > 0) then
   do k = 1, size(t)
      if (self%broker%tpool(t(k))%is_long()) call self%trade_close(t(k), exit_portion)
   end do
else if (exit_portion < 0) then
   do k = 1, size(t)
      if (self%broker%tpool(t(k))%is_short()) call self%trade_close(t(k), -exit_portion)
   end do
end if
entry_size = 0
if (self%entry_ind > 0) entry_size = self%ind(self%entry_ind)
if (entry_size > 0) then
   call self%buy(size=entry_size)
else if (entry_size < 0) then
   call self%sell(size=-entry_size)
end if
end subroutine signal_next

subroutine trailing_init(self)
class(trailing_strategy), intent(inout) :: self
call self%set_atr_periods()
end subroutine trailing_init

!> set the lookback period of the average true range (100 by default)
subroutine trailing_set_atr_periods(self, periods)
class(trailing_strategy), intent(inout) :: self
integer, intent(in), optional :: periods
real(kind=dp), allocatable :: tr(:)
integer :: p, n, i
p = 100
if (present(periods)) p = periods
n = self%data%n()
allocate (tr(n))
tr(1) = nan()
do i = 2, n
   tr(i) = max(self%data%high(i) - self%data%low(i), abs(self%data%close(i - 1) - &
      self%data%high(i)), abs(self%data%close(i - 1) - self%data%low(i)))
end do
self%atr = rolling_mean(tr, p)
do i = n - 1, 1, -1
   if (is_nan(self%atr(i))) self%atr(i) = self%atr(i + 1)
end do
end subroutine trailing_set_atr_periods

!> set the trailing stop-loss n_atr (6 by default) average true ranges from the price
subroutine trailing_set_trailing_sl(self, n_atr)
class(trailing_strategy), intent(inout) :: self
real(kind=dp), intent(in), optional :: n_atr
self%n_atr = 6
if (present(n_atr)) self%n_atr = n_atr
end subroutine trailing_set_trailing_sl

!> set the trailing stop-loss about pct (0.05 by default) below the price, as a
!> multiple of the average true range (mean(Close*pct/atr))
subroutine trailing_set_trailing_pct(self, pct)
class(trailing_strategy), intent(inout) :: self
real(kind=dp), intent(in), optional :: pct
real(kind=dp) :: p
p = 0.05_dp
if (present(pct)) p = pct
if (.not. (0 < p .and. p < 1)) call bt_error('Need pct= as rate, i.e. 5% == 0.05')
call self%set_trailing_sl(nan_mean(self%data%close*p/self%atr))
end subroutine trailing_set_trailing_pct

subroutine trailing_next(self)
class(trailing_strategy), intent(inout) :: self
integer, allocatable :: t(:)
integer :: k, i
real(kind=dp) :: sl
i = self%n
t = self%trades()
do k = 1, size(t)
   sl = self%trade_sl(t(k))
   if (self%broker%tpool(t(k))%is_long()) then
      if (is_nan(sl)) sl = neg_inf()
      call self%set_sl(t(k), max(sl, self%data%close(i) - self%atr(i)*self%n_atr))
   else
      if (is_nan(sl)) sl = pos_inf()
      call self%set_sl(t(k), min(sl, self%data%close(i) + self%atr(i)*self%n_atr))
   end if
end do
end subroutine trailing_next

! ---------------------------------------------------------------- MultiBacktest

!> run the backtest bt (its strategy and settings) on each data set in turn
!> (MultiBacktest.run); returns the statistics of each
function multi_run(bt, datas, params) result(st)
type(backtest_t), intent(in) :: bt
type(ohlc_data), intent(in) :: datas(:)
type(param_t), intent(in), optional :: params(:)
type(stats_t), allocatable :: st(:)
type(backtest_t) :: b
integer :: k
allocate (st(size(datas)))
do k = 1, size(datas)
   b = new_backtest(datas(k), bt%strategy, cash=bt%cash, spread=bt%spread, &
      commission=bt%commission_relative, commission_fixed=bt%commission_fixed, margin=bt%margin, &
      trade_on_close=bt%trade_on_close, hedging=bt%hedging, exclusive_orders=bt%exclusive_orders, &
      finalize_trades=bt%finalize_trades, fractional_unit=bt%fractional_unit)
   if (associated(bt%commission_user)) b%commission_user => bt%commission_user
   st(k) = b%run(params)
end do
end function multi_run

end module bt_lib
