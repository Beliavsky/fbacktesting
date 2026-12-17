"""Write test/reference.txt with results of backtesting.py, for test/test_backtesting.f90.

Run as: python tools/make_reference.py <path to the backtesting.py repository>

Each line is `name n v1 ... vn`. Statistics are written by key (non-alphanumeric
characters as _), times as seconds since 1970, durations in seconds (periods for
a range index). The scenarios follow backtesting.py's own tests.
"""
import os
import re
import sys
import warnings

import numpy as np
import pandas as pd

sys.path.insert(0, sys.argv[1] if len(sys.argv) > 1 else
                r'c:\python3\code\public_domain\github\backtesting.py')
warnings.filterwarnings('ignore')

# plotting needs bokeh, which is not needed here: stand in for it
import types  # noqa: E402
_plotting = types.ModuleType('backtesting._plotting')
_plotting.plot = _plotting.plot_heatmaps = _plotting.set_bokeh_output = lambda *a, **k: None
sys.modules['backtesting._plotting'] = _plotting

from backtesting import Backtest, Strategy  # noqa: E402
from backtesting.lib import (  # noqa: E402
    FractionalBacktest, MultiBacktest, OHLCV_AGG, SignalStrategy, TrailingStrategy,
    compute_stats, crossover, random_ohlc_data, resample_apply)
from backtesting.test import BTCUSD, EURUSD, GOOG, SMA  # noqa: E402

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = os.path.join(HERE, '..', 'test', 'reference.txt')
lines = []
SHORT_DATA = GOOG.iloc[:20]


def num(v):
    if v is None:
        return float('nan')
    if isinstance(v, pd.Timestamp):
        return v.value / 1e9
    if isinstance(v, pd.Timedelta):
        return v.total_seconds()
    if v is pd.NaT:
        return float('nan')
    return float(v)


def put(name, values):
    values = [num(v) for v in np.atleast_1d(np.asarray(values, dtype=object))]
    lines.append(f'{name} {len(values)} ' + ' '.join(repr(v) for v in values))


def key(k):
    return re.sub('[^A-Za-z0-9]', '_', k)


def put_stats(name, stats, trades=True, equity=False):
    for k, v in stats.items():
        if not k.startswith('_'):
            put(f'{name}.{key(k)}', [v])
    if trades:
        t = stats['_trades']
        for col in ('Size', 'EntryBar', 'ExitBar', 'EntryPrice', 'ExitPrice', 'SL', 'TP', 'PnL',
                    'Commission', 'ReturnPct'):
            put(f'{name}.trades.{col}', t[col].values if len(t) else [])
        for col in t.columns:
            if col.startswith('Entry_') or col.startswith('Exit_'):
                put(f'{name}.trades.{key(col)}', t[col].values)
    if equity:
        e = stats['_equity_curve']
        put(f'{name}.equity', e['Equity'].values)
        put(f'{name}.ddpct', e['DrawdownPct'].values)
        put(f'{name}.dddur', [num(v) for v in e['DrawdownDuration']])


class SmaCross(Strategy):
    fast = 10
    slow = 30

    def init(self):
        self.sma1 = self.I(SMA, self.data.Close, self.fast)
        self.sma2 = self.I(SMA, self.data.Close, self.slow)

    def next(self):
        if crossover(self.sma1, self.sma2):
            self.position.close()
            self.buy()
        elif crossover(self.sma2, self.sma1):
            self.position.close()
            self.sell()


class _S(Strategy):
    def init(self):
        super().init()


def coro_backtest(coroutine, data=SHORT_DATA, **kwargs):
    class S(Strategy):
        def init(self):
            self.step = coroutine(self)

        def next(self):
            try:
                next(self.step)
            except StopIteration:
                pass
    return Backtest(data, S, finalize_trades=True, **kwargs)


# --- runs on the full data sets
put_stats('goog', Backtest(GOOG, SmaCross, finalize_trades=True).run(), equity=True)
put_stats('goog_open', Backtest(GOOG, SmaCross).run())
put_stats('goog_fast5', Backtest(GOOG, SmaCross, finalize_trades=True).run(fast=5, slow=20))
put_stats('eurusd', Backtest(EURUSD, SmaCross, finalize_trades=True).run(), equity=True)
put_stats('eurusd_toc', Backtest(EURUSD, SmaCross, trade_on_close=True).run())
put_stats('btc', Backtest(BTCUSD, SmaCross, cash=1e6, finalize_trades=True).run(fast=2, slow=3))
put_stats('goog_broker', Backtest(GOOG.iloc[:100], SmaCross, cash=1000, spread=.01, margin=.1,
                                  trade_on_close=True, finalize_trades=True).run(fast=2, slow=5))
put_stats('goog_hedge', Backtest(GOOG, SmaCross, hedging=True, finalize_trades=True).run())
put_stats('goog_excl', Backtest(GOOG, SmaCross, exclusive_orders=True, commission=.002,
                                finalize_trades=True).run())
put_stats('goog_comm', Backtest(GOOG, SmaCross, commission=(5, .001), spread=.001,
                                finalize_trades=True).run())


# --- spread and commissions (test_spread_commission, test_commissions)
class SC(Strategy):
    def init(self):
        pass

    def next(self):
        if not self.position:
            self.buy()
        else:
            self.position.close()
            self.next = lambda: None


s = Backtest(SHORT_DATA, SC, cash=10000, spread=.01, commission=.01, finalize_trades=True).run()
put('sc1.entry', [s['_trades']['EntryPrice'].iloc[0]])
put('sc1.equity', s['_equity_curve']['Equity'].values)
s = Backtest(SHORT_DATA, SC, cash=10000, commission=(100, .01), finalize_trades=True).run()
put('sc2.equity', s['_equity_curve']['Equity'].values)
s = Backtest(SHORT_DATA, SC, cash=10000, commission=lambda size, price: size * price * .01,
             finalize_trades=True).run()
put('sc3.equity', s['_equity_curve']['Equity'].values)


class Comm(_S):
    def next(self):
        if len(self.data) == 2:
            self.buy(size=100, tp=3)


arr = np.r_[1, 1, 1, 2, 4, 1, 2]
df = pd.DataFrame({'Open': arr, 'High': arr, 'Low': arr, 'Close': arr})
put_stats('comm', Backtest(df, Comm, cash=5000, commission=(10, .01), finalize_trades=True).run())


# --- the assertive strategy of test_assertions (its trading, without the asserts)
class Assertive(Strategy):
    def init(self):
        self.sma = self.I(SMA, self.data.Close, 10)
        self.transpose_invalid = self.I(lambda: np.column_stack((self.data.Open, self.data.Close)))
        resample_apply('W', SMA, self.data.Close, 3)
        resample_apply('W', SMA, self.sma, 3)

    def next(self):
        if crossover(self.sma, self.data.Close):
            for order in self.orders:
                if not order.is_contingent:
                    order.cancel()
            price = self.data.Close[-1]
            sl, tp = 1.05 * price, .9 * price
            self.sell(size=.21, limit=price, stop=price, sl=sl, tp=tp)
        elif self.position:
            trade = self.trades[0]
            if self.data.index[-1] - self.data.index[trade.entry_bar] > pd.Timedelta('3 days'):
                self.position.close(.5)
                self.position.close(.5)
                self.position.close(.5)
                self.position.close()
                self.position.close()


put_stats('assertive', Backtest(GOOG, Assertive).run())


# --- regressions and order mechanics
class GH521(_S):
    def next(self):
        if self.data.Close[-1] == 100:
            self.buy(size=1, sl=90)


arr = np.r_[100, 100, 100, 50, 50]
df = pd.DataFrame({'Open': arr, 'High': arr, 'Low': arr, 'Close': arr})
put_stats('gh521', Backtest(df, GH521, cash=100, trade_on_close=True).run())


def toc_coro(strat):
    yield strat.buy(size=1, sl=90) and strat.buy(size=1, sl=80)
    yield strat.trades[0].close()
    yield


arr = np.r_[100, 101, 102, 50, 51]
df = pd.DataFrame({'Open': arr - 10, 'Close': arr, 'High': arr, 'Low': arr})
put_stats('toc1', coro_backtest(toc_coro, df, cash=250, trade_on_close=True).run())
put_stats('toc0', coro_backtest(toc_coro, df, cash=250, trade_on_close=False).run())


class SLBeforeTP(_S):
    def next(self):
        i = len(self.data.index)
        if i == 4:
            self.buy()
        if i == 5:
            t = self.trades[0]
            t.sl = 105
            t.tp = 107.9


put_stats('sl_before_tp', Backtest(SHORT_DATA, SLBeforeTP, finalize_trades=True).run())


class StopEntryTP(_S):
    def next(self):
        if len(self.data.index) == 3:
            self.sell(stop=108, tp=105, sl=113)


put_stats('stop_entry_tp', Backtest(SHORT_DATA, StopEntryTP, finalize_trades=True).run())


class SLTPValues(_S):
    def next(self):
        self.next = lambda: None
        self.buy(size=1, tp=111)
        self.buy(size=1, sl=99)


put_stats('sltp_values', Backtest(SHORT_DATA, SLTPValues, finalize_trades=True).run())


class Gapped(_S):
    def next(self):
        if len(self.data.index) == 9:
            self.buy(size=1, sl=99.5)


put_stats('gapped', Backtest(SHORT_DATA, Gapped, finalize_trades=True).run())

the_day = pd.Timestamp('2012-10-17 00:00:00')


class SameDay1(_S):
    def next(self):
        if self.data.index[-1] == the_day:
            self.buy(sl=720)


class SameDay2(_S):
    def next(self):
        if self.data.index[-1] == the_day:
            self.buy(stop=758, sl=720)


put_stats('sameday1', Backtest(GOOG, SameDay1, finalize_trades=True).run())
put_stats('sameday2', Backtest(GOOG, SameDay2, finalize_trades=True).run())


class StopBetween(_S):
    def next(self):
        if self.data.index[-1] == pd.Timestamp('2004-09-09 00:00:00'):
            self.buy(stop=104, sl=103, tp=110)


put_stats('stop_between', Backtest(GOOG, StopBetween, finalize_trades=True).run())


class ClosePortion(Strategy):
    def init(self):
        self.sma1 = self.I(SMA, self.data.Close, 10)
        self.sma2 = self.I(SMA, self.data.Close, 20)

    def next(self):
        if not self.position and crossover(self.sma1, self.sma2):
            self.buy(size=10)
        if self.position and crossover(self.sma2, self.sma1):
            self.position.close(portion=.5)


put_stats('close_portion', Backtest(GOOG, ClosePortion, spread=.002, finalize_trades=True).run())


def stop_limit(self):
    self.buy(stop=112, limit=113, size=1)
    self.sell(stop=107, limit=105, size=1)
    yield


put_stats('stop_limit', coro_backtest(stop_limit).run())


def order_tag(self):
    yield self.buy(size=2, tag=1)
    yield self.sell(size=1, tag='s')
    yield self.sell(size=1)
    yield self.buy(tag=2)
    yield self.position.close()


put_stats('order_tag', coro_backtest(order_tag).run())


def hedging(self):
    yield self.buy(size=2)
    yield self.sell(size=1)


put_stats('hedging', coro_backtest(hedging, hedging=True).run())


def exclusive(self):
    yield self.buy(size=2)
    yield self.sell(size=3)


put_stats('exclusive', coro_backtest(exclusive, exclusive_orders=True).run())


def multiple_close(self):
    yield self.buy()
    self.trades[-1].close(1)
    self.trades[-1].close(.1)
    yield


put_stats('multiple_close', coro_backtest(multiple_close).run())


def needsize(self):
    self.buy(size=1)
    self.buy(size=1)
    yield
    if self.position:
        self.sell(size=1)


put_stats('needsize', coro_backtest(needsize).run())


class Cancel(_S):
    def next(self):
        self.buy(sl=1, tp=1e3)
        if self.position:
            self.position.close()
            for order in self.orders:
                order.cancel()


put_stats('cancel', Backtest(SHORT_DATA, Cancel, finalize_trades=True).run())


class LastIteration(_S):
    def next(self):
        if not self.position:
            self.buy()
        elif len(self.data) == len(SHORT_DATA):
            self.position.close()


put_stats('last_iter0', Backtest(SHORT_DATA, LastIteration).run())
put_stats('last_iter1', Backtest(SHORT_DATA, LastIteration, finalize_trades=True).run())


# --- lib strategies
class Signal(SignalStrategy):
    def init(self):
        sma = self.data.Close.s.rolling(10).mean()
        self.set_signal(self.data.Close > sma, self.data.Close < sma)


put_stats('signal', Backtest(GOOG, Signal).run(), trades=False)


class Trailing(TrailingStrategy):
    def init(self):
        super().init()
        self.set_atr_periods(40)
        self.set_trailing_pct(.1)
        self.set_trailing_sl(3)
        self.sma = self.I(lambda: self.data.Close.s.rolling(10).mean())

    def next(self):
        super().next()
        if not self.position and self.data.Close > self.sma:
            self.buy()


put_stats('trailing', Backtest(GOOG, Trailing).run(), trades=False)

s = FractionalBacktest(BTCUSD['2015':], SmaCross, fractional_unit=1 / 1e6, cash=100,
                       finalize_trades=True).run(fast=2, slow=3)
put_stats('fractional', s)
put('fractional.ind0', [s['_strategy']._indicators[0][s['_trades']['EntryBar'].iloc[0]]])

stats = Backtest(GOOG, SmaCross).run()
long_trades = stats._trades[stats._trades.Size > 0]
put_stats('long_stats', compute_stats(stats=stats, trades=long_trades, data=GOOG,
                                      risk_free_rate=.02), trades=False)
put_stats('weekly', Backtest(GOOG.resample('W').agg(OHLCV_AGG), SmaCross).run())

# --- optimization
bt = Backtest(GOOG.iloc[:100], SmaCross)
OPT = {'fast': range(2, 5, 2), 'slow': [2, 5, 7, 9]}
s, h = bt.optimize(**OPT, return_heatmap=True)
put_stats('opt', s, trades=False)
put('opt.heatmap', h.values)
s, h = bt.optimize(**OPT, return_heatmap=True, constraint=lambda d: d.slow > 2 * d.fast)
put('opt_con.heatmap', h.values)
put('opt_con.params', np.array(h.index.tolist()).ravel())
OPT = {'fast': range(2, 10, 2), 'slow': [2, 5, 7, 9]}
for tries in (5, .3):
    s, h = bt.optimize(**OPT, max_tries=tries, random_state=0, return_heatmap=True)
    put(f'opt_tries{tries}.params', np.array(h.index.tolist()).ravel())
    put(f'opt_tries{tries}.heatmap', h.values)
s, h = Backtest(GOOG, SmaCross).optimize(fast=range(5, 30, 5), slow=range(10, 70, 10),
                                         maximize='Equity Final [$]',
                                         constraint=lambda p: p.fast < p.slow,
                                         return_heatmap=True)
put('opt_goog.heatmap', h.values)
put_stats('opt_goog', s, trades=False)
s = Backtest(GOOG, SmaCross).optimize(fast=[3], slow=[3])
put('opt_notrades.trades', [s['# Trades']])

# --- resample_apply, random data, MultiBacktest
def nested(f, depth=4):
    # resample_apply looks up 4 stack frames for a strategy
    return f() if depth == 0 else nested(f, depth - 1)


res = nested(lambda: resample_apply('D', SMA, EURUSD.Close, 10))
put('resample.count', [res.count()])
put('resample.values', res.values)
res = nested(lambda: resample_apply('W', SMA, GOOG.Close, 3))
put('resample_w.values', res.values)
gen = random_ohlc_data(GOOG, frac=1, random_state=0)
d = next(gen)
put('random.close', d.Close.values)
put('random.volume', d.Volume.values)
btm = MultiBacktest([GOOG, EURUSD, BTCUSD], SmaCross, cash=100_000, finalize_trades=True)
r = btm.run(fast=2)
put('multi.trades', r.loc['# Trades'].values)
put('multi.return', r.loc['Return [%]'].values)
heat = btm.optimize(fast=[2, 4], slow=[10, 20])
put('multi.heatmap', heat.values.ravel())

put('pip', [Backtest(GOOG, SmaCross).run()._strategy.data.pip,
            Backtest(EURUSD, SmaCross).run()._strategy.data.pip])

with open(OUT, 'w') as f:
    f.write('\n'.join(lines) + '\n')
print(len(lines), 'reference lines')
