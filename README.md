# fbacktesting

**Backtesting of trading strategies in modern Fortran.** This is a translation of
[backtesting.py](https://github.com/kernc/backtesting.py) by Zach Lûster (AGPL-3.0), without its
plotting, packaged for the [Fortran Package Manager](https://fpm.fortran-lang.org). It covers:

- **The engine.** Market, limit, stop and stop-limit orders, stop-loss and take-profit brackets,
  partial closes, spread, relative, fixed or custom commissions, margin, hedging, exclusive
  orders, trading on the close and closing trades at the end. The order and trade rules are
  backtesting.py's, line for line, including its order of processing within a bar.
- **Statistics.** backtesting.py's results: returns, annualized return, volatility and CAGR,
  Sharpe, Sortino and Calmar ratios, alpha and beta, drawdowns and their durations, trade
  statistics, SQN and the Kelly criterion. The trades table includes the indicator values at entry
  and exit. Both tables can be written as CSV.
- **Optimization.** Exhaustive or randomized grid search, with constraints and a heatmap of
  results. Model-based search with SAMBO (SCE-UA) through [fsambo](../fsambo).
- **lib.** `crossover`, `cross`, `barssince`, `quantile`, `resample_apply` (indicators on
  another time frame), `compute_stats` for a subset of trades, `random_ohlc_data`,
  `SignalStrategy`, `TrailingStrategy`, `FractionalBacktest` and `MultiBacktest`.

It needs no Python. `fpm run --example xbench --profile release` times a backtest on 9 years of
daily prices and a grid optimization of 135 runs.

```
fpm build
fpm test
fpm run --example xbacktest
```

The dependency is [fsambo](../fsambo), a Fortran translation of sambo, by path. fsambo in turn uses
[scifort](https://github.com/beliavsky/scifort) and fscikit-learn, whose PCG64 and MT19937
generators fbacktesting also uses to reproduce numpy's random choices. fbacktesting's `fpm.toml`
repeats fsambo's choice of fscikit-learn's `lbfgsb`. The first build compiles these dependencies
and takes a while.

## Example

```fortran
use backtesting
type, extends(strategy_t) :: sma_cross          ! in a module
   integer :: fast = 10, slow = 30
   integer :: sma1 = 0, sma2 = 0                  ! indicator numbers
contains
   procedure :: init, next, set_param
end type
...
subroutine init(self)
   class(sma_cross), intent(inout) :: self
   self%sma1 = self%I(sma(self%data%close, self%fast), name='SMA(C,10)')
   self%sma2 = self%I(sma(self%data%close, self%slow), name='SMA(C,30)')
end subroutine
subroutine next(self)                             ! called on each bar self%n
   class(sma_cross), intent(inout) :: self
   if (self%crossover(self%sma1, self%sma2)) then
      call self%position_close()
      call self%buy()
   else if (self%crossover(self%sma2, self%sma1)) then
      call self%position_close()
      call self%sell()
   end if
end subroutine
...
goog = read_ohlc_csv('data/GOOG.csv')
bt = new_backtest(goog, sma_cross(), cash=10000.0_dp, commission=0.002_dp)
st = bt%run()
call st%print()                                  ! as backtesting.py prints its results
st = bt%run([param('fast', 5), param('slow', 20)])
st = optimize(bt, [opt_values('fast', [5, 10, 15]), opt_values('slow', [20, 40, 60])], &
   maximize='Equity Final [$]', heatmap=hm)
st = optimize(bt, grid, method='sambo', max_tries=100.0_dp, random_state=1)
```

`sma_cross` is in the library (`bt_examples`). `example/xbacktest.f90` prints:

```
Start                          2004-08-19 00:00:00
End                            2013-03-01 00:00:00
Duration                        3116 days 00:00:00
Exposure Time [%]                         93.99441
Equity Final [$]                       39770.03122
...
SQN                                        0.74774
Kelly Criterion                            0.10248
_strategy                                 SmaCross
```

## The API

| backtesting.py | fbacktesting |
| --- | --- |
| `class S(Strategy)` with `init`, `next` | `type, extends(strategy_t)` with `init`, `next`, and `set_param` and `class_name` |
| `self.I(func, ...)` | `k = self%I(values, name=...)`: values of all bars (1 or 2 dimensions) |
| `self.sma[-1]`, `self.data.Close[-2]` | `self%ind(k)`, `self%close(ago=1)`, or `self%data%close(self%n - 1)` |
| `crossover(self.sma1, self.sma2)` | `self%crossover(k1, k2)`, or `crossover(a(:self%n), b(:self%n))` |
| `self.buy(size=, limit=, stop=, sl=, tp=, tag=)` | `call self%buy(size=, limit=, stop=, sl=, tp=, tag=, order=)` |
| `self.position.size`, `.close()` | `self%position_size()`, `call self%position_close()` |
| `self.orders`, `self.trades` | `self%orders()`, `self%trades()`: ids |
| `trade.sl = 105`, `trade.close(.5)`, `order.cancel()` | `call self%set_sl(id, 105.0_dp)`, `call self%trade_close(id, 0.5_dp)`, `call self%cancel(id)` |
| `Backtest(df, S, cash=, ...)` | `new_backtest(data, s, cash=, ...)` |
| `bt.run(fast=5)` | `bt%run([param('fast', 5)])` |
| `bt.optimize(fast=range(...), constraint=...)` | `optimize(bt, [opt_values('fast', [...])], constraint=...)` |
| `stats['Sharpe Ratio']`, `stats._trades` | `st%sharpe` or `st%get('Sharpe Ratio')`, `st%trades` |

Bars count from 1 in Fortran, but the trades table's `EntryBar` and `ExitBar` count from 0, as in
backtesting.py. Times are seconds since 1970 for a date index, or periods 0, 1, ... otherwise.
Durations are in seconds or periods.

## Tests

`fpm test` runs 1655 checks against backtesting.py's own results, written by
`tools/make_reference.py` into `test/reference.txt`. All of them pass. The scenarios follow
backtesting.py's tests:

- SmaCross on stocks, forex and bitcoin with every broker setting;
- the order and trade edge cases of its regression tests;
- its lib strategies, fractional trading and statistics of long trades;
- grid optimization, including the randomized grid, which draws the same combinations as numpy's
  `default_rng`;
- `resample_apply`, `random_ohlc_data` (the same rows as pandas' `sample`) and MultiBacktest.

The statistics, every trade and the equity curves agree to rounding error. SAMBO runs are checked
as backtesting.py checks them, by properties of the result, because fsambo does not reproduce
sambo's random numbers.

To regenerate the reference data: `python tools/make_reference.py <path to backtesting.py>`.
The script stands in for the plotting module, so bokeh is not needed.

## Differences from backtesting.py

- There is no plotting (`Backtest.plot`, `plot_heatmaps`).
- Data come from CSV files (`read_ohlc_csv`) or arrays (`make_ohlc`), not DataFrames.
- Unsorted data are an error, not sorted with a warning. Errors stop the program (`error stop`)
  where backtesting.py raises exceptions.
- Indicators are named by the `name` argument, which backtesting.py derives from the function and
  its arguments. An indicator backtesting.py would not find as an attribute of the strategy, such
  as the result of `resample_apply` kept in a local variable, does not delay the start of
  trading: declare it with `warmup=.false.`.
- `resample_apply` takes a function of the values and parameters (`series_func`, e.g.
  `sma_func`). Rules are `[k]D`, `[k]h`, `[k]min`, `[k]s`, `W`, `ME` and `YE`. `resample_ohlc`
  drops empty bins.
- `random_ohlc_data` supports only `frac=1`.
- Optimization runs the backtests in turn, not in parallel processes.
- Warnings go to standard error, each distinct message once, and are kept in `warnings_log`.
  Set `quiet_warnings` to silence them.

## License

AGPL-3.0-or-later, as backtesting.py (see `LICENSE.md`).
