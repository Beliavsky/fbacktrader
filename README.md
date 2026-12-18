# fbacktrader

**Event-driven backtesting of trading strategies in modern Fortran.** This is a translation of
[backtrader](https://github.com/mementum/backtrader) 1.9.78 by Daniel Rodriguez (GPL-3.0),
without plotting and live trading, packaged for the [Fortran Package Manager](https://fpm.fortran-lang.org).
It is a work in progress (see "Status").

- **Several data feeds at once.** Strategies trade any of them bar by bar. Feeds come from
  backtrader's CSV format, Yahoo's (with its price adjustments), a generic CSV or arrays.
- **Resampling and replay.** Resampling turns bars into larger ones (`resampledata`: minutes to
  15 minutes or days, days to weeks, months or years). It follows backtrader's choice of when a
  resampled bar is delivered, including when it is used alongside its source. Replay
  (`replaydata`) builds the larger bars tick by tick. Strategies and the broker see every tick,
  and indicators given as functions (`add_indicator_fn`) are rebuilt on each one. Both can use
  trading calendars with holidays and early closes.
- **Data filters** (functions from a feed to a feed): Heikin-Ashi bars (`heikin_ashi`), Renko
  bricks (`renko`), session filtering (`session_filter`), filling missing bars within sessions
  (`session_filler`, `data_filler`) or calendar days (`calendar_days`), splitting days into an
  open and a close bar (`day_splitter_close`), and filtering by a test (`data_filter`).
- **Timers** (`add_timer`): a time of day or the session's start or end, an offset, repeats,
  week days and month days with carry-over, and cheat timers that fire before the broker.
- **Signal strategies** (`signal_strategy`): trade on signal lines of backtrader's types (long,
  short, long-short, exits, inverted and "any" variants), with accumulation and concurrency
  options.
- **Optimization** (`optstrategy`): runs a strategy over every combination of parameter values.
- **backtrader's simulated broker:**
  - **orders:** market, close, limit, stop, stop-limit, trailing stop and trailing
    stop-limit;
  - **groups:** one-cancels-other groups and bracket orders;
  - **validity:** a date, a number of days, or the end of the day;
  - **fills:** percentage or fixed slippage, and partial fills by bar volume;
  - **execution timing:** cheat-on-close and cheat-on-open;
  - **commissions:** percentage or per contract, futures margin and multipliers, interest on
    positions, and leverage;
  - **notifications:** order notifications (submitted, accepted, partial, completed, canceled,
    expired, margin, rejected) and trades.
- **Strategies** have backtrader's hooks: `init`, `start`, `prenext`, `nextstart`, `next`,
  `next_open`, `stop`, `notify_order`, `notify_trade`, `notify_cashvalue` and `notify_fund`. They
  place orders with `buy`, `sell`, `close_position`, `cancel`, `buy_bracket`, `sell_bracket` and
  `order_target_size`, `_value` and `_percent`. Sizers decide sizes (fixed, reversing, target or
  percent of cash).
- **Indicators** are computed as backtrader computes them, exactly (sums with Python's
  `math.fsum`):
  - moving averages: SMA, EMA, SMMA, WMA, DEMA, TEMA, Hull, zero-lag EMA, Kaufman's adaptive
    (KAMA), with envelopes;
  - oscillators: RSI, MACD, the price and percentage price oscillators, stochastics, CCI,
    Williams %R, the ultimate, awesome and acceleration/deceleration oscillators, TRIX, DPO;
  - trend: Aroon (up, down and oscillator), directional movement (+DI, −DI, ADX, ADXR), Vortex;
  - volatility and statistics: ATR, Bollinger bands, standard deviation;
  - momentum, rate of change, percent change, percent rank, Williams' A/D;
  - highest, lowest, crossovers, and line arithmetic.
  
  Any array, for example from [ta-lib-fortran](../ta-lib-fortran), can be an indicator too.
- **Analyzers:**
  - TradeAnalyzer;
  - SharpeRatio and SharpeRatio_A;
  - DrawDown and TimeDrawDown;
  - Returns, TimeReturn and AnnualReturn;
  - SQN, VWR, Calmar and PeriodStats;
  - Transactions, PositionsValue and GrossLeverage;
  - LogReturnsRolling;
  - PyFolio's series.

- **A tearsheet as CSV files** (`write_tearsheet_csv`), in the place of PyFolio's charts:
  - `metrics.csv`: the quantstats metrics table, with an optional benchmark;
  - `monthly_returns.csv` and `drawdowns.csv`;
  - `equity.csv`: cash, value and return after each bar;
  - `trades.csv`: each closed trade;
  - `transactions.csv`: each fill;
  - `positions.csv`: each feed's position value and the cash after each bar.

  The returns and position values are those of backtrader's PyFolio analyzer, and the metrics
  come from [fquantstats](../fquantstats).

```
fpm build
fpm test
fpm run --example xsmacross
```

The only dependency is fquantstats, by path; it brings fffn. Both are MIT licensed.

## Example

```fortran
type, extends(strategy_t) :: sma_cross            ! in a module
   integer :: fast = 10, slow = 30, cross = 0
contains
   procedure :: init => sma_init
   procedure :: next => sma_next
end type
...
subroutine sma_init(self)
   class(sma_cross), intent(inout) :: self
   type(line_t) :: c
   c = data_line(self%datas(1), 'close')
   self%cross = self%add_indicator(bt_crossover(bt_sma(c, self%fast), bt_sma(c, self%slow)))
end subroutine
subroutine sma_next(self)
   class(sma_cross), intent(inout) :: self
   if (self%ind(self%cross) > 0) then               ! self.cross[0] > 0
      if (self%position_size() /= 0) call self%close_position()
      call self%buy()
   else if (self%ind(self%cross) < 0) then
      if (self%position_size() /= 0) call self%close_position()
      call self%sell()
   end if
end subroutine
...
type(cerebro_t), target :: ce
call ce%adddata(read_btcsv('data/2006-day-001.txt'))
call ce%broker%setcommission(commission=0.001_dp)
call ce%addsizer(fixed_size(stake=10.0_dp))
call ce%addstrategy(sma_cross())
call ce%addanalyzer(sharpe_ratio(timeframe=tf_days, annualize=.true.), 'sharpe')
call ce%run()
```

## The API

| backtrader | fbacktrader |
| --- | --- |
| `self.data.close[0]`, `[-1]` | `self%close()`, `self%close(-1)`; `data=` for other feeds |
| `self.sma = bt.ind.SMA(period=15)`; `self.sma[0]` | `k = self%add_indicator(bt_sma(c, 15))`; `self%ind(k)` |
| `o = self.buy(size=, price=, exectype=bt.Order.Limit, valid=, oco=, parent=)` | `call self%buy(size=, price=, exectype=o_limit, valid=, oco=, parent=, order=o)` |
| `valid=bt.Order.DAY` | `valid_day=.true.` |
| orders (objects) | orders' refs (integers); `self%order(ref)` gives an order's state |
| `self.position.size` | `self%position_size(data)` |
| `cerebro.broker.setcommission(...)` | `ce%broker%setcommission(...)` |
| `cerebro.addanalyzer(bt.analyzers.X, _name='x')` | `call ce%addanalyzer(x_type(...), 'x')` |
| `cerebro.resampledata(d, timeframe=bt.TimeFrame.Weeks)` | `call ce%resampledata(d, tf_weeks)` |
| `cerebro.replaydata(d, timeframe=bt.TimeFrame.Days)` | `call ce%replaydata(d, tf_days)` |
| an indicator on replayed data | `k = self%add_indicator_fn(builder)`; `builder(strategy, data)` returns its line |
| `self.add_timer(when=time(10, 30), repeat=timedelta(minutes=30))` | `k = self%add_timer(when=[10, 30], repeat=30.0_dp)`; `notify_timer(timer, when)` |
| `cerebro.optstrategy(S, fast=[5, 10])` | `call ce%optstrategy(s, [opt_values('fast', [5, 10])], runs)` |
| `data.addfilter(bt.filters.HeikinAshi)` | `d = heikin_ashi(d)` |
| PyFolio's tearsheet | `call write_tearsheet_csv(strategy, 'results', benchmark=, rf=)` |

Dates are backtrader's numbers: days since 0001-01-01, plus one (`date2num`, `num2date`).

## Tests

`fpm test` runs 233 checks against backtrader's own results, written by
`tools/make_reference.py` into `test/reference.txt`. All of them pass. The scenarios:

- an SMA crossover with every analyzer;
- the same with commissions and slippage, cheat-on-close, futures margin, and interest;
- cheat-on-open;
- a strategy that places every order type: limit, stop, stop-limit, trailing stops, close,
  day orders, cancellation, a one-cancels-other group, buy and sell brackets, and target
  size, value and percent;
- monthly rebalancing across three stocks, with positions and transactions;
- partial fills by volume;
- margin rejections;
- resampling: days to weeks, months and two days, 5 minutes to 15 minutes and to days, and
  weeks with a holiday calendar;
- a strategy on daily and weekly bars together;
- timers of every kind;
- two signal strategies;
- an optimization over a parameter grid;
- replay of days into weeks and of minutes into days, with orders and indicators checked on
  every tick;
- the data filters (except `data_filler`, whose backtrader version fails to run in 1.9.78, and
  which is checked by hand instead);
- 32 more indicator lines;
- the tearsheet's returns and positions against backtrader's PyFolio analyzer.

Every order notification, trade, cash and value after each bar matches to rounding error.
Indicators match exactly.

## Status

Done:

- the engine, in both of backtrader's modes (preloaded, and bar by bar with resampled or
  replayed data);
- the broker, orders, commissions and sizers;
- the indicators and analyzers above;
- resampling, replay, timers, trading calendars, signal strategies and optimization.

Not yet translated:

- some of backtrader's indicators: Ichimoku, parabolic SAR, KST, LRSI, RMI, Hurst, OLS, pivot
  points and others. TA-Lib's versions of many are available through ta-lib-fortran.
- `DayStepsFilter`.

Not planned: plotting, live trading and online data sources.

## Differences from backtrader

- Orders are referred to by their refs, and indicators by their numbers.
- Indicators are arrays computed in full before the run, as backtrader computes them by default.
- backtrader would stop on a division by zero in an indicator. Here it gives an infinity or NaN.

## License

GPL-3.0-or-later, as backtrader (see `LICENSE`).
