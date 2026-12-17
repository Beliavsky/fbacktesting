!> Statistics of a backtest (backtesting.py's _stats module): the trades table,
!> the equity curve and compute_stats.
module bt_stats
use bt_util
implicit none
private
public :: indicator_t, trades_table, stats_t, compute_stats, compute_drawdown_duration_peaks, &
   geometric_mean, stats_keys, is_stats_key

!> an indicator (Strategy.I): values(rows, bars)
type :: indicator_t
   character(len=:), allocatable :: name
   real(kind=dp), allocatable :: values(:, :)
   logical :: overlay = .false., scatter = .false., warmup = .true.
end type indicator_t

!> the trades table (stats._trades); times are index values, durations their
!> differences; columns of indicator values at entry and exit follow
type :: trades_table
   real(kind=dp), allocatable :: size(:), entry_price(:), exit_price(:), sl(:), tp(:), pnl(:), &
      commission(:), return_pct(:)
   integer, allocatable :: entry_bar(:), exit_bar(:)
   integer(int64), allocatable :: entry_time(:), exit_time(:)
   character(len=32), allocatable :: tag(:)
   logical, allocatable :: has_tag(:)
   character(len=64), allocatable :: ind_names(:)   !< e.g. Entry_SMA(C,10)
   real(kind=dp), allocatable :: ind_values(:, :)   !< (trades, columns)
contains
   procedure :: allocate => tt_allocate
   procedure :: n => tt_n
   procedure :: add_indicators => tt_add_indicators
   procedure :: subset => tt_subset
   procedure :: duration => tt_duration
   procedure :: write_csv => tt_write_csv
end type trades_table

!> the results of a backtest (the Series of Backtest.run); durations are in
!> seconds for a datetime index and in periods otherwise
type :: stats_t
   integer(int64) :: start = 0, end = 0
   logical :: is_datetime = .false., has_commissions = .false., has_cagr = .false.
   real(kind=dp) :: duration = 0, exposure_time = 0, equity_final = 0, equity_peak = 0, &
      commissions = 0, return_pct = 0, buy_hold_return = 0, return_ann = 0, volatility_ann = 0, &
      cagr = 0, sharpe = 0, sortino = 0, calmar = 0, alpha = 0, beta = 0, max_drawdown = 0, &
      avg_drawdown = 0, max_drawdown_duration = 0, avg_drawdown_duration = 0, win_rate = 0, &
      best_trade = 0, worst_trade = 0, avg_trade = 0, max_trade_duration = 0, &
      avg_trade_duration = 0, profit_factor = 0, expectancy = 0, sqn = 0, kelly = 0
   integer :: n_trades = 0
   integer :: warmup = 0                                 !< bars of indicator warm-up
   character(len=:), allocatable :: strategy            !< e.g. SmaCross(fast=11)
   real(kind=dp), allocatable :: equity(:), drawdown_pct(:), drawdown_duration(:)
   integer(int64), allocatable :: index(:)
   type(trades_table) :: trades
   type(indicator_t), allocatable :: indicators(:)
contains
   procedure :: get => stats_get
   procedure :: print => stats_print
   procedure :: write_equity_csv => stats_write_equity_csv
end type stats_t

character(len=24), parameter :: stats_keys(32) = [character(len=24) :: 'Start', 'End', &
   'Duration', 'Exposure Time [%]', 'Equity Final [$]', 'Equity Peak [$]', 'Commissions [$]', &
   'Return [%]', 'Buy & Hold Return [%]', 'Return (Ann.) [%]', 'Volatility (Ann.) [%]', &
   'CAGR [%]', 'Sharpe Ratio', 'Sortino Ratio', 'Calmar Ratio', 'Alpha [%]', 'Beta', &
   'Max. Drawdown [%]', 'Avg. Drawdown [%]', 'Max. Drawdown Duration', 'Avg. Drawdown Duration', &
   '# Trades', 'Win Rate [%]', 'Best Trade [%]', 'Worst Trade [%]', 'Avg. Trade [%]', &
   'Max. Trade Duration', 'Avg. Trade Duration', 'Profit Factor', 'Expectancy [%]', 'SQN', &
   'Kelly Criterion']

contains

logical function is_stats_key(key)
character(len=*), intent(in) :: key
is_stats_key = any(stats_keys == key)
end function is_stats_key

! ---------------------------------------------------------------- trades table

subroutine tt_allocate(self, m)
class(trades_table), intent(inout) :: self
integer, intent(in) :: m
allocate (self%size(m), self%entry_price(m), self%exit_price(m), self%sl(m), self%tp(m), &
   self%pnl(m), self%commission(m), self%return_pct(m), self%entry_bar(m), self%exit_bar(m), &
   self%entry_time(m), self%exit_time(m), self%tag(m), self%has_tag(m))
allocate (self%ind_names(0), self%ind_values(m, 0))
end subroutine tt_allocate

integer function tt_n(self)
class(trades_table), intent(in) :: self
tt_n = 0
if (allocated(self%size)) tt_n = size(self%size)
end function tt_n

function tt_duration(self) result(d)
class(trades_table), intent(in) :: self
real(kind=dp), allocatable :: d(:)
d = real(self%exit_time - self%entry_time, dp)
end function tt_duration

!> columns Entry_<name> and Exit_<name> (with _<row> for indicators of several rows)
subroutine tt_add_indicators(self, indicators)
class(trades_table), intent(inout) :: self
type(indicator_t), intent(in), allocatable :: indicators(:)
integer :: k, r, m, nr, j
character(len=16) :: suffix
real(kind=dp), allocatable :: tmp(:, :)
m = self%n()
if (m == 0 .or. .not. allocated(indicators)) return
do k = 1, size(indicators)
   nr = size(indicators(k)%values, 1)
   do r = 1, nr
      suffix = ''
      if (nr > 1) write (suffix, '("_",i0)') r - 1
      allocate (tmp(m, size(self%ind_names) + 2))
      tmp(:, 1:size(self%ind_names)) = self%ind_values
      do j = 1, m
         tmp(j, size(self%ind_names) + 1) = indicators(k)%values(r, self%entry_bar(j) + 1)
         tmp(j, size(self%ind_names) + 2) = indicators(k)%values(r, self%exit_bar(j) + 1)
      end do
      call move_alloc(tmp, self%ind_values)
      self%ind_names = [character(len=64) :: self%ind_names, 'Entry_'//indicators(k)%name// &
         trim(suffix), 'Exit_'//indicators(k)%name//trim(suffix)]
   end do
end do
end subroutine tt_add_indicators

!> the trades where keep is true (e.g. stats%trades%size > 0 for long trades)
function tt_subset(self, keep) result(t)
class(trades_table), intent(in) :: self
logical, intent(in) :: keep(:)
type(trades_table) :: t
t%size = pack(self%size, keep)
t%entry_price = pack(self%entry_price, keep)
t%exit_price = pack(self%exit_price, keep)
t%sl = pack(self%sl, keep)
t%tp = pack(self%tp, keep)
t%pnl = pack(self%pnl, keep)
t%commission = pack(self%commission, keep)
t%return_pct = pack(self%return_pct, keep)
t%entry_bar = pack(self%entry_bar, keep)
t%exit_bar = pack(self%exit_bar, keep)
t%entry_time = pack(self%entry_time, keep)
t%exit_time = pack(self%exit_time, keep)
t%tag = pack(self%tag, keep)
t%has_tag = pack(self%has_tag, keep)
t%ind_names = self%ind_names
allocate (t%ind_values(count(keep), size(self%ind_names)))
block
   integer :: j
   do j = 1, size(self%ind_names)
      t%ind_values(:, j) = pack(self%ind_values(:, j), keep)
   end do
end block
end function tt_subset

subroutine tt_write_csv(self, path, is_datetime)
class(trades_table), intent(in) :: self
character(len=*), intent(in) :: path
logical, intent(in) :: is_datetime
integer :: u, k, j
open (newunit=u, file=path, status='replace', action='write')
write (u, '(a)', advance='no') 'Size,EntryBar,ExitBar,EntryPrice,ExitPrice,SL,TP,PnL,Commission,'// &
   'ReturnPct,EntryTime,ExitTime,Duration,Tag'
do j = 1, size(self%ind_names)
   write (u, '(a)', advance='no') ','//trim(self%ind_names(j))
end do
write (u, '(a)') ''
do k = 1, self%n()
   write (u, '(a,",",i0,",",i0,",",a,",",a,",",a,",",a,",",a,",",a,",",a,",",a,",",a,",",a,",",a)', &
      advance='no') num_str(self%size(k), self%size(k) == aint(self%size(k))), self%entry_bar(k), self%exit_bar(k), &
      cell(self%entry_price(k)), cell(self%exit_price(k)), cell(self%sl(k)), cell(self%tp(k)), &
      cell(self%pnl(k)), cell(self%commission(k)), cell(self%return_pct(k)), &
      time_str(self%entry_time(k)), time_str(self%exit_time(k)), &
      dur_str(real(self%exit_time(k) - self%entry_time(k), dp)), trim(merge(self%tag(k), &
      repeat(' ', 32), self%has_tag(k)))
   do j = 1, size(self%ind_names)
      write (u, '(a)', advance='no') ','//cell(self%ind_values(k, j))
   end do
   write (u, '(a)') ''
end do
close (u)
contains
function cell(x) result(s)
real(kind=dp), intent(in) :: x
character(len=:), allocatable :: s
if (is_nan(x)) then
   s = ''
else
   s = py_repr(x)
end if
end function cell
function time_str(t) result(s)
integer(int64), intent(in) :: t
character(len=:), allocatable :: s
character(len=24) :: buf
if (is_datetime) then
   s = format_datetime(t)
else
   write (buf, '(i0)') t
   s = trim(buf)
end if
end function time_str
function dur_str(x) result(s)
real(kind=dp), intent(in) :: x
character(len=:), allocatable :: s
character(len=24) :: buf
if (is_datetime) then
   s = format_timedelta(x)
else
   write (buf, '(i0)') nint(x)
   s = trim(buf)
end if
end function dur_str
end subroutine tt_write_csv

! ---------------------------------------------------------------- stats

!> drawdown durations and peaks (compute_drawdown_duration_peaks): at the end of
!> each drawdown (where dd returns to 0, or the last bar) its duration in index
!> units and its peak; NaN elsewhere
subroutine compute_drawdown_duration_peaks(dd, index, durations, peaks)
real(kind=dp), intent(in) :: dd(:)
integer(int64), intent(in) :: index(:)
real(kind=dp), intent(out) :: durations(size(dd)), peaks(size(dd))
integer, allocatable :: iloc(:)
integer :: n, k, i, p
logical :: any_row
n = size(dd)
durations = nan()
peaks = nan()
allocate (iloc(0))
do i = 1, n
   if (dd(i) == 0 .or. i == n) iloc = [iloc, i]
end do
any_row = .false.
do k = 2, size(iloc)
   p = iloc(k - 1)
   i = iloc(k)
   if (i > p + 1) then
      any_row = .true.
      durations(i) = real(index(i) - index(p), dp)
      peaks(i) = nan_max(dd(p:i))
   end if
end do
if (.not. any_row) then
   where (dd == 0)
      durations = nan()
   elsewhere
      durations = dd
   end where
   peaks = durations
end if
end subroutine compute_drawdown_duration_peaks

!> the geometric mean of returns (NaN as 0; 0 if any return is -100% or worse)
real(kind=dp) function geometric_mean(returns) result(g)
real(kind=dp), intent(in) :: returns(:)
real(kind=dp), allocatable :: r(:)
r = returns
where (is_nan(r)) r = 0
r = r + 1
if (any(r <= 0)) then
   g = 0
   return
end if
if (size(r) == 0) then
   g = nan()
else
   g = exp(sum(log(r))/size(r)) - 1
end if
end function geometric_mean

!> the statistics of a backtest (compute_stats) from its trades and equity;
!> first_trading_bar is the bars of indicator warm-up (from 0)
function compute_stats(trades, equity, data, first_trading_bar, risk_free_rate, strategy, &
   indicators, has_commissions) result(s)
type(trades_table), intent(in) :: trades
real(kind=dp), intent(in) :: equity(:)
type(ohlc_data), intent(in) :: data
integer, intent(in) :: first_trading_bar
real(kind=dp), intent(in) :: risk_free_rate
character(len=*), intent(in) :: strategy
type(indicator_t), intent(in), allocatable, optional :: indicators(:)
logical, intent(in), optional :: has_commissions
type(stats_t) :: s
real(kind=dp), allocatable :: dd(:), dd_dur(:), dd_peaks(:), pl(:), returns(:), durations(:), &
   day_returns(:), eq_log(:), mkt_log(:), c(:), runmax(:)
integer, allocatable :: have_position(:)
integer :: n, k, m, ntr
real(kind=dp) :: gmean, annual, annualized, period, res, time_in_years, max_dd, cov01, cov11, &
   m1, m2, win_rate, freq_days
logical :: weekends
character(len=2) :: freq
if (.not. (-1 < risk_free_rate .and. risk_free_rate < 1)) call bt_error('risk_free_rate must be in (-1, 1)')
n = size(equity)
allocate (dd(n), dd_dur(n), dd_peaks(n), runmax(n))
runmax(1) = equity(1)
do k = 2, n
   runmax(k) = max(runmax(k - 1), equity(k))
   if (is_nan(equity(k))) runmax(k) = runmax(k - 1)
end do
dd = 1 - equity/runmax
call compute_drawdown_duration_peaks(dd, data%index, dd_dur, dd_peaks)
s%equity = equity
s%drawdown_pct = dd
s%drawdown_duration = dd_dur
s%index = data%index
s%trades = trades
s%strategy = strategy
if (present(indicators)) then
   if (allocated(indicators)) s%indicators = indicators
end if
s%is_datetime = data%is_datetime
s%warmup = first_trading_bar
pl = trades%pnl
returns = trades%return_pct
durations = trades%duration()
ntr = trades%n()
period = data_period(data%index)

s%start = data%index(1)
s%end = data%index(n)
s%duration = real(s%end - s%start, dp)
allocate (have_position(n))
have_position = 0
do k = 1, ntr
   have_position(trades%entry_bar(k) + 1:trades%exit_bar(k) + 1) = 1
end do
s%exposure_time = real(sum(have_position), dp)/n*100
s%equity_final = equity(n)
s%equity_peak = maxval(equity)
s%has_commissions = .false.
if (present(has_commissions)) then
   if (has_commissions .and. ntr > 0) then
      s%commissions = sum(trades%commission)
      s%has_commissions = s%commissions /= 0
   end if
end if
s%return_pct = (equity(n) - equity(1))/equity(1)*100
c = data%close
s%buy_hold_return = (c(n) - c(first_trading_bar + 1))/c(first_trading_bar + 1)*100

gmean = 0
annual = nan()
allocate (day_returns(0))
if (data%is_datetime) then
   freq_days = floor(period/86400)
   m = 0
   do k = 1, n
      if (day_of_week(data%index(k)) >= 5) m = m + 1
   end do
   weekends = real(m, dp)/n > 2.0_dp/7*0.6_dp
   if (freq_days == 7) then
      annual = 52; freq = 'W'
   else if (freq_days == 31) then
      annual = 12; freq = 'ME'
   else if (freq_days == 365) then
      annual = 1; freq = 'YE'
   else
      annual = merge(365, 252, weekends); freq = 'D'
   end if
   day_returns = period_returns(equity, data%index, freq)
   gmean = geometric_mean(day_returns)
end if
annualized = (1 + gmean)**annual - 1
s%return_ann = annualized*100
if (data%is_datetime) then
   s%volatility_ann = sqrt((nan_var(day_returns, 1) + (1 + gmean)**2)**annual - &
      (1 + gmean)**(2*annual))*100
else
   s%volatility_ann = nan()
end if
s%has_cagr = data%is_datetime
if (data%is_datetime) then
   time_in_years = (floor(s%duration/86400) + mod(s%duration, 86400.0_dp)/86400)/365.25_dp
   if (time_in_years /= 0) then
      s%cagr = ((s%equity_final/equity(1))**(1/time_in_years) - 1)*100
   else
      s%cagr = nan()
   end if
end if
s%sharpe = (s%return_ann - risk_free_rate*100)/or_nan(s%volatility_ann)
if (size(day_returns) > 0) then
   res = sqrt(sum(min(day_returns, 0.0_dp)**2)/size(day_returns))*sqrt(annual)
else
   res = nan()
end if
s%sortino = (annualized - risk_free_rate)/res
max_dd = nan_max(dd)
if (is_nan(max_dd)) max_dd = 0
max_dd = -max_dd
s%calmar = annualized/or_nan(-max_dd)
eq_log = log(equity(2:)/equity(:n - 1))
mkt_log = log(c(2:)/c(:n - 1))
s%beta = nan()
if (size(eq_log) > 1) then
   m1 = sum(eq_log)/size(eq_log)
   m2 = sum(mkt_log)/size(mkt_log)
   cov01 = sum((eq_log - m1)*(mkt_log - m2))/(size(eq_log) - 1)
   cov11 = sum((mkt_log - m2)**2)/(size(mkt_log) - 1)
   s%beta = cov01/cov11
end if
s%alpha = s%return_pct - risk_free_rate*100 - s%beta*(s%buy_hold_return - risk_free_rate*100)
s%max_drawdown = max_dd*100
s%avg_drawdown = -nan_mean(dd_peaks)*100
s%max_drawdown_duration = round_td(nan_max(dd_dur))
s%avg_drawdown_duration = round_td(nan_mean(dd_dur))
s%n_trades = ntr
if (ntr == 0) then
   win_rate = nan()
else
   win_rate = real(count(pl > 0), dp)/ntr
end if
s%win_rate = win_rate*100
s%best_trade = nan_max(returns)*100
s%worst_trade = nan_min(returns)*100
s%avg_trade = geometric_mean(returns)*100
s%max_trade_duration = round_td(nan_max(durations))
s%avg_trade_duration = round_td(nan_mean(durations))
s%profit_factor = sum(returns, mask=returns > 0)/or_nan(abs(sum(returns, mask=returns < 0)))
s%expectancy = nan_mean(returns)*100
s%sqn = sqrt(real(ntr, dp))*nan_mean(pl)/or_nan(nan_std(pl, 1))
s%kelly = win_rate - (1 - win_rate)/(mean_where(pl, pl > 0)/(-mean_where(pl, pl < 0)))
contains
real(kind=dp) function or_nan(x)
real(kind=dp), intent(in) :: x
or_nan = x
if (x == 0) or_nan = nan()
end function or_nan
real(kind=dp) function mean_where(x, mask)
real(kind=dp), intent(in) :: x(:)
logical, intent(in) :: mask(:)
if (count(mask) == 0) then
   mean_where = nan()
else
   mean_where = sum(x, mask=mask)/count(mask)
end if
end function mean_where
!> a duration rounded up to the resolution of the data period (_round_timedelta)
real(kind=dp) function round_td(x)
real(kind=dp), intent(in) :: x
real(kind=dp) :: r
round_td = x
if (.not. data%is_datetime .or. is_nan(x)) return
if (mod(period, 86400.0_dp) == 0) then
   r = 86400
else if (mod(period, 3600.0_dp) == 0) then
   r = 3600
else if (mod(period, 60.0_dp) == 0) then
   r = 60
else
   r = 1
end if
round_td = ceiling(x/r - 1.0e-9_dp)*r
end function round_td
end function compute_stats

!> the returns of the last equity of each calendar period (day D, week W ending
!> Sunday, month ME or year YE): equity.resample(freq).last().dropna().pct_change().dropna()
function period_returns(equity, index, freq) result(r)
real(kind=dp), intent(in) :: equity(:)
integer(int64), intent(in) :: index(:)
character(len=*), intent(in) :: freq
real(kind=dp), allocatable :: r(:), last(:)
integer(int64) :: key, prev_key, days
integer :: k, y, m, d
allocate (last(0))
prev_key = -huge(1_int64)
do k = 1, size(index)
   days = floor(real(index(k), dp)/86400)
   select case (freq)
   case ('W')
      key = days + (6 - modulo(days + 3, 7_int64))
   case ('ME')
      call civil_from_days(days, y, m, d)
      key = y*12_int64 + m
   case ('YE')
      call civil_from_days(days, y, m, d)
      key = y
   case default
      key = days
   end select
   if (key /= prev_key) then
      last = [last, equity(k)]
      prev_key = key
   else
      last(size(last)) = equity(k)
   end if
end do
last = pack(last, .not. is_nan(last))
if (size(last) < 2) then
   allocate (r(0))
else
   r = last(2:)/last(:size(last) - 1) - 1
   r = pack(r, .not. is_nan(r))
end if
end function period_returns

!> a statistic by its key in backtesting.py's results (durations in seconds or
!> periods, Start and End as index values)
real(kind=dp) function stats_get(self, key) result(v)
class(stats_t), intent(in) :: self
character(len=*), intent(in) :: key
select case (key)
case ('Start'); v = real(self%start, dp)
case ('End'); v = real(self%end, dp)
case ('Duration'); v = self%duration
case ('Exposure Time [%]'); v = self%exposure_time
case ('Equity Final [$]'); v = self%equity_final
case ('Equity Peak [$]'); v = self%equity_peak
case ('Commissions [$]'); v = merge(self%commissions, nan(), self%has_commissions)
case ('Return [%]'); v = self%return_pct
case ('Buy & Hold Return [%]'); v = self%buy_hold_return
case ('Return (Ann.) [%]'); v = self%return_ann
case ('Volatility (Ann.) [%]'); v = self%volatility_ann
case ('CAGR [%]'); v = merge(self%cagr, nan(), self%has_cagr)
case ('Sharpe Ratio'); v = self%sharpe
case ('Sortino Ratio'); v = self%sortino
case ('Calmar Ratio'); v = self%calmar
case ('Alpha [%]'); v = self%alpha
case ('Beta'); v = self%beta
case ('Max. Drawdown [%]'); v = self%max_drawdown
case ('Avg. Drawdown [%]'); v = self%avg_drawdown
case ('Max. Drawdown Duration'); v = self%max_drawdown_duration
case ('Avg. Drawdown Duration'); v = self%avg_drawdown_duration
case ('# Trades'); v = self%n_trades
case ('Win Rate [%]'); v = self%win_rate
case ('Best Trade [%]'); v = self%best_trade
case ('Worst Trade [%]'); v = self%worst_trade
case ('Avg. Trade [%]'); v = self%avg_trade
case ('Max. Trade Duration'); v = self%max_trade_duration
case ('Avg. Trade Duration'); v = self%avg_trade_duration
case ('Profit Factor'); v = self%profit_factor
case ('Expectancy [%]'); v = self%expectancy
case ('SQN'); v = self%sqn
case ('Kelly Criterion'); v = self%kelly
case default
   call bt_error('no statistic '//key)
end select
end function stats_get

!> print the statistics as backtesting.py does (5 decimals, -- for NaN)
subroutine stats_print(self, unit)
class(stats_t), intent(in) :: self
integer, intent(in), optional :: unit
integer :: u, k
character(len=:), allocatable :: v
u = 6
if (present(unit)) u = unit
do k = 1, size(stats_keys)
   select case (trim(stats_keys(k)))
   case ('Commissions [$]')
      if (.not. self%has_commissions) cycle
   case ('CAGR [%]')
      if (.not. self%has_cagr) cycle
   end select
   select case (trim(stats_keys(k)))
   case ('Start', 'End')
      if (self%is_datetime) then
         v = format_datetime(nint(self%get(trim(stats_keys(k))), int64))
      else
         v = num_str(self%get(trim(stats_keys(k))), .true.)
      end if
   case ('Duration', 'Max. Drawdown Duration', 'Avg. Drawdown Duration', 'Max. Trade Duration', &
      'Avg. Trade Duration')
      if (self%is_datetime) then
         v = format_timedelta(self%get(trim(stats_keys(k))))
      else
         v = fmt5(self%get(trim(stats_keys(k))))
      end if
   case ('# Trades')
      v = num_str(real(self%n_trades, dp), .true.)
   case default
      v = fmt5(self%get(trim(stats_keys(k))))
   end select
   write (u, '(a24,a26)') stats_keys(k), adjustr(v//repeat(' ', max(0, 26 - len(v))))
end do
write (u, '(a24,a26)') '_strategy'//repeat(' ', 15), adjustr(self%strategy//repeat(' ', max(0, 26 - len(self%strategy))))
contains
function fmt5(x) result(s)
real(kind=dp), intent(in) :: x
character(len=:), allocatable :: s
character(len=40) :: buf
if (is_nan(x)) then
   s = '--'
   return
end if
if (.not. is_finite(x)) then
   s = merge('inf ', '-inf', x > 0)
   s = trim(s)
   return
end if
write (buf, '(f0.5)') x
s = trim(adjustl(buf))
if (s(1:1) == '.') s = '0'//s
if (s(1:2) == '-.') s = '-0'//s(2:)
do while (s(len(s):len(s)) == '0')
   s = s(:len(s) - 1)
end do
if (s(len(s):len(s)) == '.') s = s(:len(s) - 1)
end function fmt5
end subroutine stats_print

!> the equity curve as CSV: index, Equity, DrawdownPct, DrawdownDuration
subroutine stats_write_equity_csv(self, path)
class(stats_t), intent(in) :: self
character(len=*), intent(in) :: path
integer :: u, k
character(len=:), allocatable :: t, dur
character(len=24) :: buf
open (newunit=u, file=path, status='replace', action='write')
write (u, '(a)') ',Equity,DrawdownPct,DrawdownDuration'
do k = 1, size(self%equity)
   if (self%is_datetime) then
      t = format_datetime(self%index(k))
   else
      write (buf, '(i0)') self%index(k)
      t = trim(buf)
   end if
   if (is_nan(self%drawdown_duration(k))) then
      dur = ''
   else if (self%is_datetime) then
      dur = format_timedelta(self%drawdown_duration(k))
   else
      dur = py_repr(self%drawdown_duration(k))
   end if
   write (u, '(a)') t//','//py_repr(self%equity(k))//','//py_repr(self%drawdown_pct(k))//','//dur
end do
close (u)
end subroutine stats_write_equity_csv

end module bt_stats
