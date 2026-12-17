!> fbacktesting compared with backtesting.py (test/reference.txt, written by
!> tools/make_reference.py), in the scenarios of backtesting.py's tests
program test_backtesting
use backtesting
use bt_test_utils
use bt_test_strategies
implicit none
type(ohlc_data) :: goog, eurusd, btc, short, df, weekly, btc15, rnd
type(ohlc_data), allocatable :: datas(:)
type(backtest_t), target :: bt
type(stats_t) :: st, st2
type(stats_t), allocatable :: sts(:)
type(heatmap_t) :: hm
type(heatmap_t), allocatable :: hms(:)
type(optimize_result) :: res
type(sma_cross) :: smac
type(same_day) :: sd
type(ohlc_generator) :: gen
type(opt_param), allocatable :: grid(:)
real(kind=dp), allocatable :: arr(:), x(:), y(:)
integer :: k, i, first

quiet_warnings = .true.
call load_reference()
goog = read_ohlc_csv('data/GOOG.csv')
eurusd = read_ohlc_csv('data/EURUSD.csv')
btc = read_ohlc_csv('data/BTCUSD.csv')
short = goog%slice(1, 20)

! --- library functions
call check_true('barssince', barssince([.true., .false., .false.]) == 2 .and. &
   .not. is_finite(barssince([.false., .false., .false.])) .and. &
   barssince([.false., .false., .false.], 0.0_dp) == 0)
call check_true('cross', cross([0.0_dp, 1.0_dp], [1.0_dp, 0.0_dp]) .and. &
   cross([1.0_dp, 0.0_dp], [0.0_dp, 1.0_dp]) .and. .not. cross([1.0_dp, 0.0_dp], [1.0_dp, 0.0_dp]))
call check_true('crossover', crossover([0.0_dp, 1.0_dp], [1.0_dp, 0.0_dp]) .and. &
   crossover([0.0_dp, 1.0_dp], 0.5_dp) .and. .not. crossover([1.0_dp, 0.0_dp], [1.0_dp, 0.0_dp]) &
   .and. .not. crossover([0.0_dp], [1.0_dp]))
call check_true('quantile', quantile([1.0_dp, 3.0_dp, 2.0_dp], 0.5_dp) == 2 .and. &
   quantile_rank([1.0_dp, 3.0_dp, 2.0_dp]) == 0.5_dp)
block
   real(kind=dp) :: dur(7), peaks(7)
   integer(int64) :: idx(7)
   idx = [(int(i, int64), i=0, 6)]
   call compute_drawdown_duration_peaks([0.0_dp, 1.0_dp, 7.0_dp, 0.0_dp, 4.0_dp, 0.0_dp, 0.0_dp], &
      idx, dur, peaks)
   call check('drawdown.durations', dur, expected=[nan(), nan(), nan(), 3.0_dp, nan(), 2.0_dp, nan()])
   call check('drawdown.peaks', peaks, expected=[nan(), nan(), nan(), 7.0_dp, nan(), 4.0_dp, nan()])
end block
call check('pip', [goog%pip(), eurusd%pip()])
call check_true('py_repr', py_repr(100.34_dp) == '100.34' .and. py_repr(1.0e-5_dp) == '1e-05' &
   .and. py_repr(100.0_dp) == '100.0' .and. py_repr(0.1_dp + 0.2_dp) == '0.30000000000000004' &
   .and. py_repr(1.0e16_dp) == '1e+16' .and. py_repr(123456.789_dp) == '123456.789')

! --- runs on the full data sets
bt = new_backtest(goog, smac, finalize_trades=.true.)
st = bt%run()
call check_stats('goog', st, equity=.true.)
call check_true('goog strategy name', st%strategy == 'SmaCross')
st = bt%run([param('fast', 11)])
call check_true('goog strategy name with params', st%strategy == 'SmaCross(fast=11)')
bt = new_backtest(goog, smac)
call check_stats('goog_open', bt%run())
bt = new_backtest(goog, smac, finalize_trades=.true.)
call check_stats('goog_fast5', bt%run([param('fast', 5), param('slow', 20)]))
bt = new_backtest(eurusd, smac, finalize_trades=.true.)
call check_stats('eurusd', bt%run(), equity=.true.)
bt = new_backtest(eurusd, smac, trade_on_close=.true.)
call check_stats('eurusd_toc', bt%run())
bt = new_backtest(btc, smac, cash=1.0e6_dp, finalize_trades=.true.)
call check_stats('btc', bt%run([param('fast', 2), param('slow', 3)]))
bt = new_backtest(goog%slice(1, 100), smac, cash=1000.0_dp, spread=0.01_dp, margin=0.1_dp, &
   trade_on_close=.true., finalize_trades=.true.)
call check_stats('goog_broker', bt%run([param('fast', 2), param('slow', 5)]))
bt = new_backtest(goog, smac, hedging=.true., finalize_trades=.true.)
call check_stats('goog_hedge', bt%run())
bt = new_backtest(goog, smac, exclusive_orders=.true., commission=0.002_dp, finalize_trades=.true.)
call check_stats('goog_excl', bt%run())
bt = new_backtest(goog, smac, commission=0.001_dp, commission_fixed=5.0_dp, spread=0.001_dp, &
   finalize_trades=.true.)
call check_stats('goog_comm', bt%run())

! --- spread and commissions
bt = new_backtest(short, sc_strategy(), cash=10000.0_dp, spread=0.01_dp, commission=0.01_dp, &
   finalize_trades=.true.)
st = bt%run()
call check('sc1.entry', [st%trades%entry_price(1)])
call check('sc1.equity', st%equity, atol=1.0e-8_dp)
bt = new_backtest(short, sc_strategy(), cash=10000.0_dp, commission=0.01_dp, &
   commission_fixed=100.0_dp, finalize_trades=.true.)
st = bt%run()
call check('sc2.equity', st%equity, atol=1.0e-8_dp)
bt = new_backtest(short, sc_strategy(), cash=10000.0_dp, commission_func=size_commission, &
   finalize_trades=.true.)
st = bt%run()
call check('sc3.equity', st%equity, atol=1.0e-8_dp)
arr = [1.0_dp, 1.0_dp, 1.0_dp, 2.0_dp, 4.0_dp, 1.0_dp, 2.0_dp]
df = make_ohlc(arr, arr, arr, arr)
bt = new_backtest(df, comm_strategy(), cash=5000.0_dp, commission=0.01_dp, &
   commission_fixed=10.0_dp, finalize_trades=.true.)
call check_stats('comm', bt%run())

! --- order mechanics
bt = new_backtest(goog, assertive())
call check_stats('assertive', bt%run())
arr = [100.0_dp, 100.0_dp, 100.0_dp, 50.0_dp, 50.0_dp]
bt = new_backtest(make_ohlc(arr, arr, arr, arr), gh521(), cash=100.0_dp, trade_on_close=.true.)
call check_stats('gh521', bt%run())
arr = [100.0_dp, 101.0_dp, 102.0_dp, 50.0_dp, 51.0_dp]
df = make_ohlc(arr - 10, arr, arr, arr)
bt = new_backtest(df, toc_coro(), cash=250.0_dp, trade_on_close=.true., finalize_trades=.true.)
call check_stats('toc1', bt%run())
bt = new_backtest(df, toc_coro(), cash=250.0_dp, trade_on_close=.false., finalize_trades=.true.)
call check_stats('toc0', bt%run())
bt = new_backtest(short, sl_before_tp(), finalize_trades=.true.)
call check_stats('sl_before_tp', bt%run())
bt = new_backtest(short, stop_entry_tp(), finalize_trades=.true.)
call check_stats('stop_entry_tp', bt%run())
bt = new_backtest(short, sltp_values(), finalize_trades=.true.)
call check_stats('sltp_values', bt%run())
bt = new_backtest(short, gapped(), finalize_trades=.true.)
call check_stats('gapped', bt%run())
the_day = days_from_civil(2012, 10, 17)*86400
sd%use_stop = .false.
bt = new_backtest(goog, sd, finalize_trades=.true.)
call check_stats('sameday1', bt%run())
sd%use_stop = .true.
bt = new_backtest(goog, sd, finalize_trades=.true.)
call check_stats('sameday2', bt%run())
bt = new_backtest(goog, stop_between(), finalize_trades=.true.)
call check_stats('stop_between', bt%run())
bt = new_backtest(goog, close_portion(), spread=0.002_dp, finalize_trades=.true.)
call check_stats('close_portion', bt%run())
bt = new_backtest(short, stop_limit(), finalize_trades=.true.)
call check_stats('stop_limit', bt%run())
bt = new_backtest(short, order_tag(), finalize_trades=.true.)
st = bt%run()
call check_stats('order_tag', st)
call check_true('order_tag tags', all(st%trades%tag == ['1', '1', '2']))
bt = new_backtest(short, hedging_coro(), hedging=.true., finalize_trades=.true.)
call check_stats('hedging', bt%run())
bt = new_backtest(short, exclusive_coro(), exclusive_orders=.true., finalize_trades=.true.)
call check_stats('exclusive', bt%run())
bt = new_backtest(short, multiple_close(), finalize_trades=.true.)
call check_stats('multiple_close', bt%run())
bt = new_backtest(short, needsize(), finalize_trades=.true.)
call check_stats('needsize', bt%run())
bt = new_backtest(short, cancel_strategy(), finalize_trades=.true.)
call check_stats('cancel', bt%run())
bt = new_backtest(short, last_iter())
call check_stats('last_iter0', bt%run())
bt = new_backtest(short, last_iter(), finalize_trades=.true.)
call check_stats('last_iter1', bt%run())

! --- lib strategies and statistics
bt = new_backtest(goog, signal_test())
call check_stats('signal', bt%run(), trades=.false.)
bt = new_backtest(goog, trailing_test())
call check_stats('trailing', bt%run(), trades=.false.)
first = 0
do k = 1, btc%n()
   if (btc%index(k) >= days_from_civil(2015, 1, 1)*86400) then
      first = k
      exit
   end if
end do
btc15 = btc%slice(first, btc%n())
bt = new_backtest(btc15, smac, cash=100.0_dp, fractional_unit=1.0e-6_dp, finalize_trades=.true.)
st = bt%run([param('fast', 2), param('slow', 3)])
call check_stats('fractional', st)
call check('fractional.ind0', [st%indicators(1)%values(1, st%trades%entry_bar(1) + 1)])
bt = new_backtest(goog, smac)
st = bt%run()
st2 = lib_compute_stats(st, goog, st%trades%size > 0, 0.02_dp)
call check_stats('long_stats', st2, trades=.false.)
weekly = resample_ohlc(goog, 'W')
bt = new_backtest(weekly, smac)
call check_stats('weekly', bt%run())

! --- optimization
bt = new_backtest(goog%slice(1, 100), smac)
grid = [opt_values('fast', [2, 4]), opt_values('slow', [2, 5, 7, 9])]
st = optimize(bt, grid, heatmap=hm)
call check_stats('opt', st, trades=.false.)
call check('opt.heatmap', hm%values)
st2 = optimize(bt, grid, maximize_func=sqn_of)
call check_true('opt maximize function', st2%sqn == st%sqn .and. st2%strategy == st%strategy)
st = optimize(bt, grid, constraint=slow_over_twice_fast, heatmap=hm)
call check('opt_con.heatmap', hm%values)
call check('opt_con.params', reshape(transpose(hm%params), [size(hm%params)]))
grid = [opt_values('fast', [2, 4, 6, 8]), opt_values('slow', [2, 5, 7, 9])]
st = optimize(bt, grid, max_tries=5.0_dp, random_state=0, heatmap=hm)
call check('opt_tries5.params', reshape(transpose(hm%params), [size(hm%params)]))
call check('opt_tries5.heatmap', hm%values)
st = optimize(bt, grid, max_tries=0.3_dp, random_state=0, heatmap=hm)
call check('opt_tries0.3.params', reshape(transpose(hm%params), [size(hm%params)]))
call check('opt_tries0.3.heatmap', hm%values)
bt = new_backtest(goog, smac)
grid = [opt_values('fast', [5, 10, 15, 20, 25]), opt_values('slow', [10, 20, 30, 40, 50, 60])]
st = optimize(bt, grid, maximize='Equity Final [$]', constraint=fast_below_slow, heatmap=hm)
call check('opt_goog.heatmap', hm%values)
call check_stats('opt_goog', st, trades=.false.)
st = optimize(bt, [opt_values('fast', [3]), opt_values('slow', [3])])
call check('opt_notrades.trades', [real(st%n_trades, dp)])
! SAMBO (fsambo's SCE-UA): as backtesting.py's test_method_sambo
bt = new_backtest(goog%slice(1, 100), smac, finalize_trades=.true.)
grid = [opt_values('fast', [(i, i=2, 19)]), opt_values('slow', [(real(i, dp), i=2, 19)], kind='c')]
st = optimize(bt, grid, method='sambo', max_tries=30.0_dp, constraint=fast_below_slow, &
   random_state=2, heatmap=hm, optimization=res)
call check_true('sambo heatmap max > 1.1', maxval(hm%values) > 1.1_dp)
call check_true('sambo heatmap min > -2', minval(hm%values) > -2)
call check_true('sambo best = heatmap max', -res%fun == maxval(hm%values))
call check_true('sambo best run', st%sqn == maxval(hm%values))
bt = new_backtest(goog%slice(1, 100), smac)
grid = [opt_values('fast', [2, 4, 6, 8]), opt_values('slow', [2, 5, 7, 9])]
st = optimize(bt, grid, method='sambo', max_tries=6.0_dp, random_state=0, heatmap=hm)
call check_true('sambo max_tries 6', size(hm%values) <= 6 .and. size(hm%values) >= 1)

! --- resample_apply, random data, MultiBacktest
y = resample_apply(eurusd%index, eurusd%close, 'D', sma_func, [10.0_dp])
call check('resample.count', [real(count(.not. is_nan(y)), dp)])
call check('resample.values', y, atol=1.0e-12_dp)
call check_true('resample count ratio', abs(real(count(.not. is_nan(y)), dp)/size(y) - 0.9634_dp) &
   < 1.0e-12_dp)
y = resample_apply(goog%index, goog%close, 'W', sma_func, [3.0_dp])
call check('resample_w.values', y, atol=1.0e-12_dp)
gen = random_ohlc_data(goog, random_state=0)
rnd = gen%next()
call check('random.close', rnd%close, atol=1.0e-9_dp)
call check('random.volume', rnd%volume)
call check_true('random shape', rnd%n() == goog%n() .and. all(rnd%index == goog%index))
datas = [goog, eurusd, btc]
bt = new_backtest(goog, smac, cash=100000.0_dp, finalize_trades=.true.)
sts = multi_run(bt, datas, [param('fast', 2)])
call check('multi.trades', [(real(sts(k)%n_trades, dp), k=1, 3)])
call check('multi.return', [(sts(k)%return_pct, k=1, 3)], rtol=1.0e-9_dp)
hms = multi_optimize(bt, datas, [opt_values('fast', [2, 4]), opt_values('slow', [10, 20])])
x = [((hms(k)%values(i), k=1, 3), i=1, 4)]
call check('multi.heatmap', x, rtol=1.0e-9_dp)

call finish_tests()

contains

real(kind=dp) function size_commission(size, price)
real(kind=dp), intent(in) :: size, price
size_commission = size*price*0.01_dp
end function size_commission

real(kind=dp) function sqn_of(s)
type(stats_t), intent(in) :: s
sqn_of = s%sqn
end function sqn_of

logical function slow_over_twice_fast(v)
real(kind=dp), intent(in) :: v(:)
slow_over_twice_fast = v(2) > 2*v(1)
end function slow_over_twice_fast

logical function fast_below_slow(v)
real(kind=dp), intent(in) :: v(:)
fast_below_slow = v(1) < v(2)
end function fast_below_slow

!> the name of a statistic as in reference.txt
function key(k) result(s)
character(len=*), intent(in) :: k
character(len=len(k)) :: s
integer :: j
s = k
do j = 1, len(k)
   select case (k(j:j))
   case ('A':'Z', 'a':'z', '0':'9')
   case default
      s(j:j) = '_'
   end select
end do
end function key

!> compare the statistics (and the trades and equity) of a run with backtesting.py's
subroutine check_stats(name, s, trades, equity)
character(len=*), intent(in) :: name
type(stats_t), intent(in) :: s
logical, intent(in), optional :: trades, equity
integer :: k, j
logical :: do_trades
character(len=:), allocatable :: n
do k = 1, size(stats_keys)
   n = name//'.'//key(trim(stats_keys(k)))
   if (has_ref(n)) then
      call check(n, [s%get(trim(stats_keys(k)))], atol=1.0e-9_dp, rtol=1.0e-9_dp)
   else if (trim(stats_keys(k)) == 'Commissions [$]' .and. s%has_commissions) then
      call check_true(n//' (absent in backtesting.py)', .false.)
   end if
end do
do_trades = .true.
if (present(trades)) do_trades = trades
if (do_trades) then
   call check(name//'.trades.Size', s%trades%size)
   call check(name//'.trades.EntryBar', real(s%trades%entry_bar, dp))
   call check(name//'.trades.ExitBar', real(s%trades%exit_bar, dp))
   call check(name//'.trades.EntryPrice', s%trades%entry_price, rtol=1.0e-12_dp)
   call check(name//'.trades.ExitPrice', s%trades%exit_price, rtol=1.0e-12_dp)
   call check(name//'.trades.SL', s%trades%sl, rtol=1.0e-12_dp)
   call check(name//'.trades.TP', s%trades%tp, rtol=1.0e-12_dp)
   call check(name//'.trades.PnL', s%trades%pnl, atol=1.0e-8_dp, rtol=1.0e-10_dp)
   call check(name//'.trades.Commission', s%trades%commission, atol=1.0e-8_dp, rtol=1.0e-10_dp)
   call check(name//'.trades.ReturnPct', s%trades%return_pct, atol=1.0e-12_dp, rtol=1.0e-10_dp)
   do j = 1, size(s%trades%ind_names)
      n = name//'.trades.'//key(trim(s%trades%ind_names(j)))
      if (has_ref(n)) call check(n, s%trades%ind_values(:, j), atol=1.0e-9_dp)
   end do
end if
if (present(equity)) then
   if (equity) then
      call check(name//'.equity', s%equity, atol=1.0e-8_dp, rtol=1.0e-12_dp)
      call check(name//'.ddpct', s%drawdown_pct, atol=1.0e-12_dp)
      call check(name//'.dddur', s%drawdown_duration)
   end if
end if
end subroutine check_stats

end program test_backtesting
