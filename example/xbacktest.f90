!> Backtest a moving-average crossover strategy on Google's daily prices
!> (2004-2013), print its statistics and trades, and optimize its parameters
program xbacktest
use backtesting
implicit none
type(ohlc_data) :: goog
type(backtest_t) :: bt
type(stats_t) :: st
type(heatmap_t) :: hm
type(sma_cross) :: strategy
integer :: k
goog = read_ohlc_csv('data/GOOG.csv')
bt = new_backtest(goog, strategy, cash=10000.0_dp, commission=0.002_dp, exclusive_orders=.true.)
st = bt%run()
call st%print()
print '(/,a)', 'first trades:'
print '(a8,2a6,2a10,a12)', 'Size', 'Entry', 'Exit', 'EntryPx', 'ExitPx', 'PnL'
do k = 1, 5
   print '(i8,2i6,2f10.2,f12.2)', nint(st%trades%size(k)), st%trades%entry_bar(k), st%trades%exit_bar(k), &
      st%trades%entry_price(k), st%trades%exit_price(k), st%trades%pnl(k)
end do
call st%trades%write_csv('trades.csv', st%is_datetime)
call st%write_equity_csv('equity.csv')

! grid search maximizing the final equity, with fast < slow
st = optimize(bt, [opt_values('fast', [5, 10, 15, 20, 25]), opt_values('slow', [10, 20, 30, 40, 50, 60])], &
   maximize='Equity Final [$]', constraint=fast_below_slow, heatmap=hm)
print '(/,a,a,a,f0.2)', 'best of the grid: ', st%strategy, ', final equity ', st%equity_final
call hm%write_csv('heatmap.csv')
! model-based search with SAMBO (SCE-UA)
st = optimize(bt, [opt_values('fast', [(k, k=2, 40)]), opt_values('slow', [(k, k=10, 100)])], &
   maximize='Equity Final [$]', method='sambo', max_tries=100.0_dp, constraint=fast_below_slow, &
   random_state=1)
print '(a,a,a,f0.2)', 'best found by SAMBO: ', st%strategy, ', final equity ', st%equity_final
print '(a)', 'wrote trades.csv, equity.csv and heatmap.csv'
contains
logical function fast_below_slow(v)
real(kind=dp), intent(in) :: v(:)
fast_below_slow = v(1) < v(2)
end function fast_below_slow
end program xbacktest
