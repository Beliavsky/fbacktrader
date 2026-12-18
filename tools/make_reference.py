"""Write test/reference.txt with results of backtrader, for test/test_backtrader.f90.

Run as: python tools/make_reference.py [path to the backtrader repository]

Each line is `name n v1 ... vn`. For each scenario: every order notification
(ref, status, executed size, price, value, commission, pnl, date), every trade
notification, the cash and value after each bar, indicators and analyzers.
"""
import itertools
import math
import os
import sys
import warnings

sys.path.insert(0, sys.argv[1] if len(sys.argv) > 1 else
                r'c:\python3\code\public_domain\github\backtrader')
warnings.filterwarnings('ignore')
import backtrader as bt  # noqa: E402

HERE = os.path.dirname(os.path.abspath(__file__))
DATA = os.path.join(HERE, '..', 'data')
OUT = os.path.join(HERE, '..', 'test', 'reference.txt')
lines = []


def num(v):
    if v is None:
        return float('nan')
    return float(v)


def put(name, values):
    values = [num(v) for v in values]
    lines.append(f'{name} {len(values)} ' + ' '.join(repr(v) for v in values))


def reset():
    bt.Order.refbasis = itertools.count(1)
    bt.trade.Trade.refbasis = itertools.count(1)


class Recorder(bt.Analyzer):
    """cash and value after each bar"""
    def start(self):
        self.cash, self.value = [], []

    def next(self):
        self.cash.append(self.strategy.broker.getcash())
        self.value.append(self.strategy.broker.getvalue())


class Base(bt.Strategy):
    """records the notifications"""
    def __init__(self):
        self.onotes = []
        self.tnotes = []

    def notify_order(self, o):
        e = o.executed
        self.onotes += [o.ref, o.status, e.size, e.price, e.value, e.comm, e.pnl, e.dt]

    def notify_trade(self, t):
        self.tnotes += [t.ref, t.status, t.size, t.price, t.value, t.commission, t.pnl,
                        t.pnlcomm, t.barlen, t.baropen, t.barclose, t.dtopen, t.dtclose]


def run(name, strat, datas, broker=None, sizer=None, analyzers=(), cheat_on_open=False,
        **params):
    reset()
    c = bt.Cerebro(cheat_on_open=cheat_on_open)
    for d in datas:
        c.adddata(d)
    c.addstrategy(strat, **params)
    c.addanalyzer(Recorder, _name='rec')
    for an, kw, aname in analyzers:
        c.addanalyzer(an, _name=aname, **kw)
    if sizer is not None:
        c.addsizer(sizer[0], **sizer[1])
    if broker is not None:
        broker(c.broker)
    s = c.run()[0]
    put(f'{name}.orders', s.onotes)
    put(f'{name}.trades', s.tnotes)
    rec = s.analyzers.rec
    put(f'{name}.cash', rec.cash)
    put(f'{name}.value', rec.value)
    return s


def day1(**kw):
    return bt.feeds.BacktraderCSVData(dataname=os.path.join(DATA, '2006-day-001.txt'), **kw)


def yahoo(f, **kw):
    import datetime
    return bt.feeds.YahooFinanceCSVData(dataname=os.path.join(DATA, f),
                                        fromdate=datetime.datetime(2011, 1, 1),
                                        todate=datetime.datetime(2013, 12, 31), **kw)


# --- indicators on 2006-day-001
class Inds(bt.Strategy):
    def __init__(self):
        c = self.data.close
        self.i = dict(
            sma=bt.ind.SMA(c, period=15), ema=bt.ind.EMA(c, period=15),
            smma=bt.ind.SMMA(c, period=15), wma=bt.ind.WMA(c, period=15),
            rsi=bt.ind.RSI(c, period=14), atr=bt.ind.ATR(self.data, period=14),
            hi=bt.ind.Highest(c, period=10), lo=bt.ind.Lowest(c, period=10),
            mom=bt.ind.Momentum(c, period=12), roc=bt.ind.ROC(c, period=12),
            cross=bt.ind.CrossOver(bt.ind.SMA(c, period=5), bt.ind.SMA(c, period=20)),
            stddev=bt.ind.StdDev(c, period=20))
        self.macd = bt.ind.MACDHisto(c)
        self.bb = bt.ind.BollingerBands(c)
        self.st = bt.ind.Stochastic(self.data)
        self.stf = bt.ind.StochasticFast(self.data)

    def next(self):
        pass

    def stop(self):
        for k, v in self.i.items():
            put(f'ind.{k}', v.array)
        put('ind.macd', self.macd.macd.array)
        put('ind.signal', self.macd.signal.array)
        put('ind.histo', self.macd.histo.array)
        put('ind.bbmid', self.bb.mid.array)
        put('ind.bbtop', self.bb.top.array)
        put('ind.bbbot', self.bb.bot.array)
        put('ind.stk', self.st.percK.array)
        put('ind.std', self.st.percD.array)
        put('ind.stfk', self.stf.percK.array)
        put('ind.stfd', self.stf.percD.array)


reset()
c = bt.Cerebro(stdstats=False)
c.adddata(day1())
c.addstrategy(Inds)
c.run()


# --- an SMA crossover with every analyzer
class SmaCross(Base):
    params = (('fast', 10), ('slow', 30))

    def __init__(self):
        super().__init__()
        self.cross = bt.ind.CrossOver(bt.ind.SMA(period=self.p.fast), bt.ind.SMA(period=self.p.slow))

    def next(self):
        if self.cross[0] > 0:
            if self.position:
                self.close()
            self.buy()
        elif self.cross[0] < 0:
            if self.position:
                self.close()
            self.sell()


ANALYZERS = [
    (bt.analyzers.TradeAnalyzer, {}, 'ta'),
    (bt.analyzers.SharpeRatio, {}, 'sharpe'),
    (bt.analyzers.SharpeRatio_A, {'timeframe': bt.TimeFrame.Days}, 'sharpe_d'),
    (bt.analyzers.DrawDown, {}, 'dd'),
    (bt.analyzers.TimeDrawDown, {'timeframe': bt.TimeFrame.Weeks}, 'tdd'),
    (bt.analyzers.Returns, {}, 'ret'),
    (bt.analyzers.SQN, {}, 'sqn'),
    (bt.analyzers.TimeReturn, {'timeframe': bt.TimeFrame.Months}, 'tret'),
    (bt.analyzers.AnnualReturn, {}, 'annual'),
    (bt.analyzers.VWR, {}, 'vwr'),
    (bt.analyzers.Calmar, {}, 'calmar'),
    (bt.analyzers.PeriodStats, {'timeframe': bt.TimeFrame.Months}, 'pstats'),
    (bt.analyzers.LogReturnsRolling, {'timeframe': bt.TimeFrame.Days, 'compression': 5}, 'lrr'),
    (bt.analyzers.GrossLeverage, {}, 'glev'),
]


def put_analyzers(name, s):
    a = s.analyzers
    ta = a.ta.get_analysis()

    def g(d, *ks):
        for k in ks:
            if k not in d:
                return float('nan')
            d = d[k]
        return d
    put(f'{name}.ta', [g(ta, 'total', 'total'), g(ta, 'total', 'open'), g(ta, 'total', 'closed'),
                       g(ta, 'streak', 'won', 'longest'), g(ta, 'streak', 'lost', 'longest'),
                       g(ta, 'pnl', 'gross', 'total'), g(ta, 'pnl', 'net', 'average'),
                       g(ta, 'won', 'total'), g(ta, 'won', 'pnl', 'max'), g(ta, 'lost', 'pnl', 'max'),
                       g(ta, 'long', 'total'), g(ta, 'long', 'pnl', 'average'),
                       g(ta, 'short', 'pnl', 'won', 'total'), g(ta, 'len', 'average'),
                       g(ta, 'len', 'max'), g(ta, 'len', 'min'), g(ta, 'len', 'won', 'min'),
                       g(ta, 'len', 'long', 'won', 'average'), g(ta, 'len', 'short', 'lost', 'max')])
    put(f'{name}.sharpe', [a.sharpe.get_analysis()['sharperatio']])
    put(f'{name}.sharpe_d', [a.sharpe_d.get_analysis()['sharperatio']])
    dd = a.dd.get_analysis()
    put(f'{name}.dd', [dd.len, dd.drawdown, dd.moneydown, dd.max.len, dd.max.drawdown,
                       dd.max.moneydown])
    t = a.tdd.get_analysis()
    put(f'{name}.tdd', [t['maxdrawdown'], t['maxdrawdownperiod']])
    r = a.ret.get_analysis()
    put(f'{name}.ret', [r['rtot'], r['ravg'], r['rnorm'], r['rnorm100']])
    q = a.sqn.get_analysis()
    put(f'{name}.sqn', [q.sqn, q.trades])
    put(f'{name}.tret', list(a.tret.get_analysis().values()))
    put(f'{name}.annual', list(a.annual.get_analysis().values()))
    put(f'{name}.vwr', [a.vwr.get_analysis()['vwr']])
    put(f'{name}.calmar', list(a.calmar.get_analysis().values()))
    p = a.pstats.get_analysis()
    put(f'{name}.pstats', [p['average'], p['stddev'], p['positive'], p['negative'],
                           p['nochange'], p['best'], p['worst']])
    put(f'{name}.lrr', list(a.lrr.get_analysis().values()))
    put(f'{name}.glev', list(a.glev.get_analysis().values()))


s = run('sma', SmaCross, [day1()], sizer=(bt.sizers.FixedSize, {'stake': 10}),
        analyzers=ANALYZERS)
put_analyzers('sma', s)


def comm_slip(b):
    b.setcommission(commission=0.001)
    b.set_slippage_perc(0.005)


run('sma_comm', SmaCross, [day1()], broker=comm_slip, sizer=(bt.sizers.FixedSize, {'stake': 10}),
    fast=5, slow=20)
run('sma_coc', SmaCross, [day1()], broker=lambda b: b.set_coc(True),
    sizer=(bt.sizers.PercentSizer, {'percents': 50}))
run('sma_fut', SmaCross, [day1()],
    broker=lambda b: b.setcommission(commission=2.0, margin=1000.0, mult=10.0),
    sizer=(bt.sizers.FixedReverser, {'stake': 2}))
run('sma_int', SmaCross, [day1()],
    broker=lambda b: b.setcommission(commission=0.001, interest=0.05, interest_long=True),
    sizer=(bt.sizers.AllInSizerInt, {}))


# --- cheat on open
class Coo(Base):
    def __init__(self):
        super().__init__()
        self.sma = bt.ind.SMA(period=10)

    def next_open(self):
        if not self.position and self.data.open[0] > self.sma[0]:
            self.buy(size=2)
        elif self.position and self.data.open[0] < self.sma[0]:
            self.close()

    def next(self):
        pass


run('coo', Coo, [day1()], cheat_on_open=True)


# --- order types
class Orders(Base):
    def next(self):
        n = len(self)
        c = self.data.close[0]
        if n == 5:
            self.buy(size=3, exectype=bt.Order.Limit, price=c * 0.99, valid=5)  # valid ignored (float)
        elif n == 12:
            self.buy(size=2, exectype=bt.Order.Stop, price=c * 1.01)
        elif n == 20:
            self.sell(size=1, exectype=bt.Order.StopLimit, price=c * 0.99, plimit=c * 0.985)
        elif n == 30:
            self.sell(size=2, exectype=bt.Order.StopTrail, trailamount=20.0)
        elif n == 45:
            self.buy(size=1, exectype=bt.Order.StopTrailLimit, trailpercent=0.01, price=c,
                     plimit=c * 1.002)
        elif n == 60:
            self.buy(size=4, exectype=bt.Order.Close)
        elif n == 70:
            o = self.buy(size=1, exectype=bt.Order.Limit, price=c * 0.95,
                         valid=bt.Order.DAY)
        elif n == 75:
            self.o1 = self.buy(size=1, exectype=bt.Order.Limit, price=c * 0.97)
        elif n == 78:
            self.cancel(self.o1)
        elif n == 80:
            o1 = self.buy(size=1, exectype=bt.Order.Limit, price=c * 0.995)
            self.sell(size=1, exectype=bt.Order.Stop, price=c * 0.98, oco=o1)
            self.buy(size=1, exectype=bt.Order.Stop, price=c * 1.005, oco=o1)
        elif n == 100:
            self.buy_bracket(size=5, price=c * 0.995, stopprice=c * 0.97, limitprice=c * 1.03)
        elif n == 140:
            self.sell_bracket(size=5, price=c * 1.002, stopprice=c * 1.03, limitprice=c * 0.97)
        elif n == 180:
            self.order_target_size(target=10)
        elif n == 190:
            self.order_target_value(target=20000.0)
        elif n == 200:
            self.order_target_percent(target=0.3)
        elif n == 240:
            self.order_target_size(target=0)


run('orders', Orders, [day1()], broker=lambda b: b.set_cash(100000.0))


# --- several assets: rebalancing with order_target_percent
class Rebalance(Base):
    def next(self):
        if len(self) % 21 == 1:
            n = len(self.datas)
            for i, d in enumerate(self.datas):
                self.order_target_percent(data=d, target=0.3 if i != len(self) % n else 0.05)


MULTI_ANALYZERS = ANALYZERS + [
    (bt.analyzers.PositionsValue, {'cash': True}, 'pv'),
    (bt.analyzers.Transactions, {}, 'tx'),
    (bt.analyzers.PyFolio, {}, 'pf'),
]
s = run('multi', Rebalance, [yahoo('yhoo-1996-2014.txt'), yahoo('orcl-1995-2014.txt'),
                             yahoo('nvda-1999-2014.txt')],
        broker=lambda b: b.setcommission(commission=0.0005), analyzers=MULTI_ANALYZERS)
put_analyzers('multi', s)
pv = s.analyzers.pv.get_analysis()
put('multi.pv', [x for v in pv.values() for x in v])
tx = s.analyzers.tx.get_analysis()
put('multi.tx', [x for v in tx.values() for e in v for x in (e[0], e[1], e[2], e[4])])
pf = s.analyzers.pf.get_analysis()
put('multi.pf_returns', list(pf['returns'].values()))
put('multi.pf_positions', [x for k, v in pf['positions'].items() if k != 'Datetime' for x in v])


# --- partial fills by volume
def filler(b):
    b.set_cash(1e8)
    b.set_filler(bt.broker.fillers.FixedBarPerc(perc=0.5))


class BigOrders(Base):
    def next(self):
        if len(self) in (3, 40):
            self.buy(size=4000000)
        elif len(self) == 120:
            self.close()


run('filler', BigOrders, [yahoo('yhoo-1996-2014.txt')], broker=filler)
run('margin', BigOrders, [yahoo('yhoo-1996-2014.txt')])


# --- stage 2: resampling, timers, signals, optimization, calendars
import datetime as _dt


class Noop(Base):
    def next(self):
        pass


def put_feed(name, d):
    put(f'{name}.dt', d.datetime.array)
    put(f'{name}.o', d.open.array)
    put(f'{name}.h', d.high.array)
    put(f'{name}.l', d.low.array)
    put(f'{name}.c', d.close.array)
    put(f'{name}.v', d.volume.array)


def resampled(name, path, tf, comp, cal=None, **kw):
    reset()
    c = bt.Cerebro()
    if cal is not None:
        c.addcalendar(cal)
    d = bt.feeds.BacktraderCSVData(dataname=os.path.join(DATA, path), **kw)
    c.resampledata(d, timeframe=tf, compression=comp)
    c.addstrategy(Noop)
    s = c.run()[0]
    put_feed(name, s.datas[0])


resampled('rs_week', '2006-day-001.txt', bt.TimeFrame.Weeks, 1)
resampled('rs_month', '2006-day-001.txt', bt.TimeFrame.Months, 1)
resampled('rs_day2', '2006-day-001.txt', bt.TimeFrame.Days, 2)
resampled('rs_15min', '2006-min-005.txt', bt.TimeFrame.Minutes, 15, timeframe=bt.TimeFrame.Minutes,
          compression=5)
resampled('rs_daily', '2006-min-005.txt', bt.TimeFrame.Days, 1, timeframe=bt.TimeFrame.Minutes,
          compression=5)
resampled('rs_daily_eos', '2006-min-005.txt', bt.TimeFrame.Days, 1, timeframe=bt.TimeFrame.Minutes,
          compression=5, sessionend=_dt.time(17, 15))
HOLIDAYS = [_dt.date(2006, 4, 14), _dt.date(2006, 12, 29), _dt.date(2006, 6, 2)]
resampled('rs_week_cal', '2006-day-001.txt', bt.TimeFrame.Weeks, 1,
          cal=bt.TradingCalendar(holidays=HOLIDAYS))


class TwoFrames(Base):
    def __init__(self):
        super().__init__()
        self.wsma = bt.ind.SMA(self.data1, period=5)

    def next(self):
        if not self.position and self.data0.close[0] > self.wsma[0]:
            self.buy(size=2)
        elif self.position and self.data0.close[0] < self.wsma[0]:
            self.close()


reset()
c = bt.Cerebro()
d = bt.feeds.BacktraderCSVData(dataname=os.path.join(DATA, '2006-day-001.txt'))
c.adddata(d)
c.resampledata(d, timeframe=bt.TimeFrame.Weeks)
c.addstrategy(TwoFrames)
c.addanalyzer(Recorder, _name='rec')
s = c.run()[0]
put('twoframes.orders', s.onotes)
put('twoframes.value', s.analyzers.rec.value)


class Timers(Base):
    def __init__(self):
        super().__init__()
        self.tnotes2 = []
        self.mytimers = []
        self.mytimers.append(self.add_timer(when=_dt.time(10, 30), repeat=_dt.timedelta(minutes=30),
                       weekdays=[1, 3, 5]))
        self.mytimers.append(self.add_timer(when=bt.timer.SESSION_END, cheat=True))
        self.mytimers.append(self.add_timer(when=_dt.time(9, 0), offset=_dt.timedelta(minutes=20),
                                            monthdays=[3, 15, 31], monthcarry=True))

    def notify_timer(self, timer, when, *args, **kwargs):
        tid = self.mytimers.index(timer) + 1 if timer in self.mytimers else 1001
        self.tnotes2 += [tid, bt.date2num(when), len(self)]

    def next(self):
        pass


reset()
c = bt.Cerebro()
c.adddata(bt.feeds.BacktraderCSVData(dataname=os.path.join(DATA, '2006-min-005.txt'),
                                     timeframe=bt.TimeFrame.Minutes, compression=5,
                                     sessionend=_dt.time(17, 15)))
c.addstrategy(Timers)
c.add_timer(when=_dt.time(12, 0), strats=True, weekdays=[2], weekcarry=True)
s = c.run()[0]
put('timers', s.tnotes2)


class Sig(bt.SignalStrategy):
    def __init__(self):
        self.onotes = []
        sma = bt.ind.SMA(period=20)
        self.signal_add(bt.SIGNAL_LONGSHORT, self.data.close - sma)

    def notify_order(self, o):
        e = o.executed
        self.onotes += [o.ref, o.status, e.size, e.price, e.value, e.comm, e.pnl, e.dt]


class Sig2(Sig):
    def __init__(self):
        self.onotes = []
        sma = bt.ind.SMA(period=10)
        self.signal_add(bt.SIGNAL_LONG, self.data.close - sma)
        self.signal_add(bt.SIGNAL_LONGEXIT, bt.ind.CrossOver(self.data.close, bt.ind.SMA(period=30)))


for name, cls in (('sig', Sig), ('sig2', Sig2)):
    reset()
    c = bt.Cerebro()
    c.adddata(day1())
    c.addstrategy(cls)
    c.addsizer(bt.sizers.FixedSize, stake=2)
    c.addanalyzer(Recorder, _name='rec')
    s = c.run()[0]
    put(f'{name}.orders', s.onotes)
    put(f'{name}.value', s.analyzers.rec.value)

reset()
c = bt.Cerebro(maxcpus=1)
c.adddata(day1())
c.optstrategy(SmaCross, fast=[5, 10], slow=[20, 30])
c.addsizer(bt.sizers.FixedSize, stake=1)
c.addanalyzer(bt.analyzers.Returns, _name='ret')
runs = c.run()
put('opt', [r[0].analyzers.ret.get_analysis()['rtot'] for r in runs])


# --- replay: bars built tick by tick
class ReplaySma(Base):
    def __init__(self):
        super().__init__()
        self.sma = bt.ind.SMA(period=3)
        self.seen = []

    def next(self):
        self.seen.append(self.sma[0])
        if not self.position and self.data.close[0] > self.sma[0]:
            self.buy(size=1)
        elif self.position and self.data.close[0] < self.sma[0]:
            self.close()


class ReplayEma(Base):
    def __init__(self):
        super().__init__()
        self.ema = bt.ind.EMA(period=5)
        self.seen = []

    def next(self):
        self.seen.append(self.ema[0])
        if not self.position and self.data.close[0] > self.ema[0]:
            self.buy(size=1, exectype=bt.Order.Stop, price=self.data.close[0] * 1.001)
        elif self.position and self.data.close[0] < self.ema[0]:
            self.close()


for name, cls, path, kw, tf in (
        ('replay_w', ReplaySma, '2006-day-001.txt', {}, bt.TimeFrame.Weeks),
        ('replay_d', ReplayEma, '2006-min-005.txt',
         dict(timeframe=bt.TimeFrame.Minutes, compression=5), bt.TimeFrame.Days)):
    reset()
    c = bt.Cerebro()
    c.replaydata(bt.feeds.BacktraderCSVData(dataname=os.path.join(DATA, path), **kw), timeframe=tf)
    c.addstrategy(cls)
    c.addanalyzer(Recorder, _name='rec')
    s = c.run()[0]
    put(f'{name}.orders', s.onotes)
    put(f'{name}.value', s.analyzers.rec.value)
    put(f'{name}.seen', s.seen)


# --- filters
def filtered(name, path, filters=(), datacls=None, dkw=None, **kw):
    reset()
    c = bt.Cerebro()
    d = bt.feeds.BacktraderCSVData(dataname=os.path.join(DATA, path), **kw)
    for f, fkw in filters:
        d.addfilter(f, **fkw)
    if datacls is not None:
        d = datacls(dataname=d, **(dkw or {}))
    c.adddata(d)
    c.addstrategy(Noop)
    s = c.run()[0]
    put_feed(name, s.datas[0])


MIN5 = dict(timeframe=bt.TimeFrame.Minutes, compression=5, sessionstart=_dt.time(9, 0),
            sessionend=_dt.time(17, 30))
filtered('f_ha', '2006-day-001.txt', [(bt.filters.HeikinAshi, {})])
filtered('f_renko', '2006-day-001.txt', [(bt.filters.Renko, {'size': 20.0})])
filtered('f_renko_auto', '2006-day-001.txt', [(bt.filters.Renko, {'hilo': True})])
filtered('f_session', '2006-min-005.txt', [(bt.filters.SessionFilter, {})],
         **dict(MIN5, sessionstart=_dt.time(10, 0), sessionend=_dt.time(16, 0)))
filtered('f_sfiller', '2006-min-005.txt', [(bt.filters.SessionFiller, {})], **MIN5)
filtered('f_caldays', '2006-day-001.txt', [(bt.filters.CalendarDays, {'fill_price': 0})])
filtered('f_split', '2006-day-001.txt', [(bt.filters.DaySplitter_Close, {})],
         sessionstart=_dt.time(9, 0), sessionend=_dt.time(17, 30))


# --- more indicators
class Inds2(bt.Strategy):
    def __init__(self):
        c = self.data.close
        self.lines_ = dict(
            dema=bt.ind.DEMA(c, period=10), tema=bt.ind.TEMA(c, period=10),
            hma=bt.ind.HMA(c, period=16), zlema=bt.ind.ZLEMA(c, period=12),
            kama=bt.ind.KAMA(c, period=10), cci=bt.ind.CCI(self.data),
            wr=bt.ind.WilliamsR(self.data), wad=bt.ind.WilliamsAD(self.data),
            uo=bt.ind.UltimateOscillator(self.data), dpo=bt.ind.DPO(c, period=20),
            dpo21=bt.ind.DPO(c, period=21), pctchange=bt.ind.PctChange(c, period=10),
            pctrank=bt.ind.PercentRank(c, period=20), ao=bt.ind.AwesomeOscillator(self.data),
            accdec=bt.ind.AccelerationDecelerationOscillator(self.data))
        self.env = bt.ind.SMAEnvelope(c, period=20)
        self.ppo = bt.ind.PPO(c)
        self.po = bt.ind.PriceOscillator(c)
        self.aroon = bt.ind.AroonUpDownOscillator(self.data)
        self.dm = bt.ind.DirectionalMovement(self.data)
        self.trix = bt.ind.TrixSignal(c)
        self.vortex = bt.ind.Vortex(self.data)

    def next(self):
        pass

    def stop(self):
        for k, v in self.lines_.items():
            put(f'ind2.{k}', v.array)
        put('ind2.envtop', self.env.top.array)
        put('ind2.envbot', self.env.bot.array)
        put('ind2.po', self.po.po.array)
        put('ind2.ppo', self.ppo.ppo.array)
        put('ind2.ppo_signal', self.ppo.signal.array)
        put('ind2.ppo_histo', self.ppo.histo.array)
        put('ind2.aroonup', self.aroon.aroonup.array)
        put('ind2.aroondown', self.aroon.aroondown.array)
        put('ind2.aroonosc', self.aroon.aroonosc.array)
        put('ind2.plusdi', self.dm.plusDI.array)
        put('ind2.minusdi', self.dm.minusDI.array)
        put('ind2.adx', self.dm.adx.array)
        put('ind2.adxr', self.dm.adxr.array)
        put('ind2.trix', self.trix.trix.array)
        put('ind2.trix_signal', self.trix.signal.array)
        put('ind2.vi_plus', self.vortex.vi_plus.array)
        put('ind2.vi_minus', self.vortex.vi_minus.array)


reset()
c = bt.Cerebro()
c.adddata(day1())
c.addstrategy(Inds2)
c.run()

with open(OUT, 'w') as f:
    f.write('\n'.join(lines) + '\n')
print(len(lines), 'reference lines')
