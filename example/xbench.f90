!> Time a backtest of SmaCross on 9 years of daily prices and a grid optimization
!> of its parameters (backtesting.py's test_run_speed and test_optimize_speed)
program xbench
use backtesting
implicit none
type(ohlc_data) :: goog
type(backtest_t) :: bt
type(stats_t) :: st
type(sma_cross) :: strategy
integer(kind=8) :: t0, t1, rate
integer :: k
integer, parameter :: nrep = 20
goog = read_ohlc_csv('data/GOOG.csv')
bt = new_backtest(goog, strategy, finalize_trades=.true.)
call system_clock(t0, rate)
do k = 1, nrep
   st = bt%run()
end do
call system_clock(t1)
print '(a,f8.4,a)', 'run (2148 bars):          ', real(t1 - t0, kind(1.0d0))/rate/nrep, ' s'
bt = new_backtest(goog%slice(1, 100), strategy)
call system_clock(t0)
st = optimize(bt, [opt_values('fast', [(k, k=2, 18, 2)]), opt_values('slow', [(k, k=10, 38, 2)])])
call system_clock(t1)
print '(a,f8.4,a)', 'optimize (135 runs):      ', real(t1 - t0, kind(1.0d0))/rate, ' s'
end program xbench
