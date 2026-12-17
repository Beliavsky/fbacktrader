!> fbacktrader compared with backtrader (test/reference.txt, written by
!> tools/make_reference.py)
program test_backtrader
use backtrader
use test_utils
use bt_base, only: is_nan
use test_strats
use test_strats2
use test_strats3
implicit none
type(data_feed) :: day1, yh, orc, nv
type(line_t) :: c, l1, l2, l3
real(kind=dp) :: y2011, y2013
class(strategy_t), pointer :: s

call load_reference()
day1 = read_btcsv('data/2006-day-001.txt')
y2011 = date2num(2011, 1, 1)
y2013 = date2num(2013, 12, 31)
yh = read_yahoo_csv('data/yhoo-1996-2014.txt', fromdate=y2011, todate=y2013)
orc = read_yahoo_csv('data/orcl-1995-2014.txt', fromdate=y2011, todate=y2013)
nv = read_yahoo_csv('data/nvda-1999-2014.txt', fromdate=y2011, todate=y2013)

! --- indicators
c = data_line(day1, 'close')
call chk('ind.sma', bt_sma(c, 15))
call chk('ind.ema', bt_ema(c, 15))
call chk('ind.smma', bt_smma(c, 15))
call chk('ind.wma', bt_wma(c, 15))
call chk('ind.rsi', bt_rsi(c, 14))
call chk('ind.atr', bt_atr(day1, 14))
call chk('ind.hi', bt_highest(c, 10))
call chk('ind.lo', bt_lowest(c, 10))
call chk('ind.mom', bt_momentum(c, 12))
call chk('ind.roc', bt_roc(c, 12))
call chk('ind.cross', bt_crossover(bt_sma(c, 5), bt_sma(c, 20)))
call chk('ind.stddev', bt_stddev(c, 20))
call bt_macd(c, l1, l2, l3)
call chk('ind.macd', l1)
call chk('ind.signal', l2)
call chk('ind.histo', l3)
call bt_bollinger(c, l1, l2, l3)
call chk('ind.bbmid', l1)
call chk('ind.bbtop', l2)
call chk('ind.bbbot', l3)
call bt_stochastic(day1, l1, l2)
call chk('ind.stk', l1)
call chk('ind.std', l2)
call bt_stochastic(day1, l1, l2, fast=.true.)
call chk('ind.stfk', l1)
call chk('ind.stfd', l2)

! --- strategies
call scenario_sma()
call scenario('sma_comm', 2)
call scenario('sma_coc', 3)
call scenario('sma_fut', 4)
call scenario('sma_int', 5)
call scenario('coo', 6)
call scenario('orders', 7)
call scenario_multi()
call scenario('filler', 8)
call scenario('margin', 9)
call stage2()

call finish_tests()

contains

subroutine chk(name, l)
character(len=*), intent(in) :: name
type(line_t), intent(in) :: l
call check(name, l%v, atol=1.0e-12_dp, rtol=1.0e-13_dp)
end subroutine chk

subroutine check_run(name, st)
character(len=*), intent(in) :: name
class(strategy_t), intent(in) :: st
select type (st)
class is (base_rec)
   if (.not. allocated(st%onotes)) then
      call check(name//'.orders', [real(kind=dp) ::])
   else
      call check(name//'.orders', st%onotes, atol=1.0e-9_dp, rtol=1.0e-12_dp)
   end if
   if (.not. allocated(st%tnotes)) then
      call check(name//'.trades', [real(kind=dp) ::])
   else
      call check(name//'.trades', st%tnotes, atol=1.0e-9_dp, rtol=1.0e-12_dp)
   end if
end select
call check(name//'.cash', st%hist_cash, atol=1.0e-9_dp, rtol=1.0e-12_dp)
call check(name//'.value', st%hist_value, atol=1.0e-9_dp, rtol=1.0e-12_dp)
end subroutine check_run

subroutine add_analyzers(ce)
type(cerebro_t), intent(inout) :: ce
call ce%addanalyzer(trade_analyzer(), 'ta')
call ce%addanalyzer(sharpe_ratio(), 'sharpe')
call ce%addanalyzer(sharpe_ratio(timeframe=tf_days, annualize=.true.), 'sharpe_d')
call ce%addanalyzer(drawdown_an(), 'dd')
call ce%addanalyzer(time_drawdown(timeframe=tf_weeks), 'tdd')
call ce%addanalyzer(returns_an(), 'ret')
call ce%addanalyzer(sqn_an(), 'sqn')
call ce%addanalyzer(time_return(timeframe=tf_months), 'tret')
call ce%addanalyzer(annual_return(), 'annual')
call ce%addanalyzer(vwr_an(), 'vwr')
call ce%addanalyzer(calmar_an(), 'calmar')
call ce%addanalyzer(period_stats(timeframe=tf_months), 'pstats')
call ce%addanalyzer(log_returns_rolling(timeframe=tf_days, compression=5), 'lrr')
call ce%addanalyzer(gross_leverage(), 'glev')
end subroutine add_analyzers

subroutine check_analyzers(name, st)
character(len=*), intent(in) :: name
class(strategy_t), intent(in), target :: st
class(analyzer_t), pointer :: a
real(kind=dp), parameter :: rt = 1.0e-9_dp, at = 1.0e-12_dp
a => st%get_analyzer('ta')
select type (a)
type is (trade_analyzer)
   call check_present(name//'.ta', [real(a%total_total, dp), real(a%total_open, dp), &
      real(a%total_closed, dp), real(a%streak_won_longest, dp), real(a%streak_lost_longest, dp), &
      a%pnl_gross_total, a%pnl_net_average, a%won%total, a%won%pnl_max, a%lost%pnl_max, &
      a%long_total, a%long_pnl_average, a%short_pnl_won%pnl_total, a%len%average, a%len%max, a%len%min, &
      a%len_won%min, a%len_long_won%average, a%len_short_lost%max], atol=at, rtol=rt)
end select
a => st%get_analyzer('sharpe')
select type (a)
type is (sharpe_ratio)
   call check(name//'.sharpe', [a%sharperatio], atol=at, rtol=rt)
end select
a => st%get_analyzer('sharpe_d')
select type (a)
type is (sharpe_ratio)
   call check(name//'.sharpe_d', [a%sharperatio], atol=at, rtol=rt)
end select
a => st%get_analyzer('dd')
select type (a)
type is (drawdown_an)
   call check(name//'.dd', [a%len, a%drawdown, a%moneydown, a%max_len, a%max_drawdown, &
      a%max_moneydown], atol=at, rtol=rt)
end select
a => st%get_analyzer('tdd')
select type (a)
type is (time_drawdown)
   call check(name//'.tdd', [a%maxdrawdown, real(a%maxdrawdownperiod, dp)], atol=at, rtol=rt)
end select
a => st%get_analyzer('ret')
select type (a)
type is (returns_an)
   call check(name//'.ret', [a%rtot, a%ravg, a%rnorm, a%rnorm100], atol=at, rtol=rt)
end select
a => st%get_analyzer('sqn')
select type (a)
type is (sqn_an)
   call check(name//'.sqn', [a%sqn, real(a%trades, dp)], atol=at, rtol=rt)
end select
a => st%get_analyzer('tret')
select type (a)
type is (time_return)
   call check(name//'.tret', a%rets, atol=at, rtol=rt)
end select
a => st%get_analyzer('annual')
select type (a)
type is (annual_return)
   call check(name//'.annual', a%rets, atol=at, rtol=rt)
end select
a => st%get_analyzer('vwr')
select type (a)
type is (vwr_an)
   call check(name//'.vwr', [a%vwr], atol=at, rtol=rt)
end select
a => st%get_analyzer('calmar')
select type (a)
type is (calmar_an)
   call check(name//'.calmar', a%rets, atol=at, rtol=rt)
end select
a => st%get_analyzer('pstats')
select type (a)
type is (period_stats)
   call check(name//'.pstats', [a%average, a%stddev, real(a%positive, dp), &
      real(a%negative, dp), real(a%nochange, dp), a%best, a%worst], atol=at, rtol=rt)
end select
a => st%get_analyzer('lrr')
select type (a)
type is (log_returns_rolling)
   call check(name//'.lrr', a%rets, atol=at, rtol=rt)
end select
a => st%get_analyzer('glev')
select type (a)
type is (gross_leverage)
   call check(name//'.glev', a%lev, atol=at, rtol=rt)
end select
end subroutine check_analyzers

!> compare where the reference has values (backtrader omits keys never set)
subroutine check_present(name, x, atol, rtol)
character(len=*), intent(in) :: name
real(kind=dp), intent(in) :: x(:), atol, rtol
real(kind=dp), allocatable :: e(:), y(:)
e = ref(name)
y = x
where (is_nan(e)) y = e
call check(name, y, atol=atol, rtol=rtol)
end subroutine check_present

subroutine scenario_sma()
type(cerebro_t), target :: ce
call ce%adddata(day1)
call ce%addstrategy(sma_cross())
call ce%addsizer(fixed_size(stake=10.0_dp))
call add_analyzers(ce)
call ce%run()
s => ce%strategy()
call check_run('sma', s)
call check_analyzers('sma', s)
end subroutine scenario_sma

subroutine scenario_multi()
type(cerebro_t), target :: ce
class(analyzer_t), pointer :: a
real(kind=dp), allocatable :: x(:)
integer :: k
call ce%adddata(yh)
call ce%adddata(orc)
call ce%adddata(nv)
call ce%broker%setcommission(commission=0.0005_dp)
call ce%addstrategy(rebalance())
call add_analyzers(ce)
call ce%addanalyzer(positions_value(cash=.true.), 'pv')
call ce%addanalyzer(transactions_an(), 'tx')
call ce%run()
s => ce%strategy()
call check_run('multi', s)
call check_analyzers('multi', s)
a => s%get_analyzer('pv')
select type (a)
type is (positions_value)
   x = reshape(transpose(a%values), [size(a%values)])
   call check('multi.pv', x, atol=1.0e-9_dp, rtol=1.0e-12_dp)
end select
a => s%get_analyzer('tx')
select type (a)
type is (transactions_an)
   x = [real(kind=dp) ::]
   do k = 1, size(a%size)
      x = [x, a%size(k), a%price(k), real(a%data(k) - 1, dp), a%value(k)]
   end do
   call check('multi.tx', x, atol=1.0e-9_dp, rtol=1.0e-12_dp)
end select
end subroutine scenario_multi

subroutine scenario(name, kind)
character(len=*), intent(in) :: name
integer, intent(in) :: kind
type(cerebro_t), target :: ce
select case (kind)
case (2)
   call ce%adddata(day1)
   call ce%broker%setcommission(commission=0.001_dp)
   call ce%broker%set_slippage_perc(0.005_dp)
   call ce%addsizer(fixed_size(stake=10.0_dp))
   call ce%addstrategy(sma_cross(), [param('fast', 5), param('slow', 20)])
case (3)
   call ce%adddata(day1)
   ce%broker%coc = .true.
   call ce%addsizer(percent_sizer(percents=50.0_dp))
   call ce%addstrategy(sma_cross())
case (4)
   call ce%adddata(day1)
   call ce%broker%setcommission(commission=2.0_dp, margin=1000.0_dp, mult=10.0_dp)
   call ce%addsizer(fixed_reverser(stake=2.0_dp))
   call ce%addstrategy(sma_cross())
case (5)
   call ce%adddata(day1)
   call ce%broker%setcommission(commission=0.001_dp, interest=0.05_dp, interest_long=.true.)
   call ce%addsizer(percent_sizer(percents=100.0_dp, retint=.true.))
   call ce%addstrategy(sma_cross())
case (6)
   call ce%adddata(day1)
   ce%cheat_on_open = .true.
   call ce%addstrategy(coo_strat())
case (7)
   call ce%adddata(day1)
   call ce%broker%set_cash(100000.0_dp)
   ce%broker%p_cash = 100000.0_dp
   call ce%addstrategy(orders_strat())
case (8)
   call ce%adddata(yh)
   ce%broker%p_cash = 1.0e8_dp
   call ce%broker%set_filler(filler_fixedbarperc, perc=0.5_dp)
   call ce%addstrategy(big_orders())
case (9)
   call ce%adddata(yh)
   call ce%addstrategy(big_orders())
end select
call ce%run()
s => ce%strategy()
call check_run(name, s)
end subroutine scenario

subroutine stage2()
type(data_feed) :: m5, m5eos
type(trading_calendar) :: cal
real(kind=dp), allocatable :: x(:)
integer :: k
m5 = read_btcsv('data/2006-min-005.txt', timeframe=tf_minutes, compression=5)
m5eos = read_btcsv('data/2006-min-005.txt', timeframe=tf_minutes, compression=5, &
   sessionend=[17, 15, 0, 0])
call chk_feed('rs_week', resample_data(day1, tf_weeks))
call chk_feed('rs_month', resample_data(day1, tf_months))
call chk_feed('rs_day2', resample_data(day1, tf_days, 2))
call chk_feed('rs_15min', resample_data(m5, tf_minutes, 15))
call chk_feed('rs_daily', resample_data(m5, tf_days))
call chk_feed('rs_daily_eos', resample_data(m5eos, tf_days))
cal%holidays = [ordinal(2006, 4, 14), ordinal(2006, 12, 29), ordinal(2006, 6, 2)]
block
   type(data_feed) :: dcal
   dcal = day1
   dcal%calendar = cal
   call chk_feed('rs_week_cal', resample_data(dcal, tf_weeks))
end block
! a strategy on daily and weekly bars
block
   type(cerebro_t), target :: ce
   call ce%adddata(day1)
   call ce%resampledata(day1, tf_weeks)
   call ce%addstrategy(two_frames())
   call ce%run()
   s => ce%strategy()
   select type (s)
   class is (base_rec)
      call check('twoframes.orders', s%onotes, atol=1.0e-9_dp, rtol=1.0e-12_dp)
   end select
   call check('twoframes.value', s%hist_value, atol=1.0e-9_dp, rtol=1.0e-12_dp)
end block
! timers
block
   type(cerebro_t), target :: ce
   call ce%adddata(m5eos)
   call ce%addstrategy(timers_strat())
   k = ce%add_timer(when=[12, 0], strats=.true., weekdays=[2], weekcarry=.true.)
   call ce%run()
   s => ce%strategy()
   select type (s)
   type is (timers_strat)
      call check('timers', s%tnotes2, atol=1.0e-9_dp, rtol=1.0e-12_dp)
   end select
end block
! signal strategies
block
   type(cerebro_t), target :: ce
   call ce%adddata(day1)
   call ce%addstrategy(sig_strat())
   call ce%addsizer(fixed_size(stake=2.0_dp))
   call ce%run()
   s => ce%strategy()
   select type (s)
   class is (sig_strat)
      call check('sig.orders', s%onotes, atol=1.0e-9_dp, rtol=1.0e-12_dp)
   end select
   call check('sig.value', s%hist_value, atol=1.0e-9_dp, rtol=1.0e-12_dp)
end block
block
   type(cerebro_t), target :: ce
   call ce%adddata(day1)
   call ce%addstrategy(sig2_strat())
   call ce%addsizer(fixed_size(stake=2.0_dp))
   call ce%run()
   s => ce%strategy()
   select type (s)
   class is (sig_strat)
      call check('sig2.orders', s%onotes, atol=1.0e-9_dp, rtol=1.0e-12_dp)
   end select
   call check('sig2.value', s%hist_value, atol=1.0e-9_dp, rtol=1.0e-12_dp)
end block
! optimization
block
   type(cerebro_t), target :: ce
   type(strategy_box), allocatable :: runs(:)
   class(analyzer_t), pointer :: a
   call ce%adddata(day1)
   call ce%addsizer(fixed_size(stake=1.0_dp))
   call ce%addanalyzer(returns_an(), 'ret')
   call ce%optstrategy(sma_cross(), [opt_values('fast', [5, 10]), opt_values('slow', [20, 30])], &
      runs)
   allocate (x(size(runs)))
   do k = 1, size(runs)
      a => runs(k)%s%get_analyzer('ret')
      select type (a)
      type is (returns_an)
         x(k) = a%rtot
      end select
   end do
   call check('opt', x, atol=1.0e-12_dp, rtol=1.0e-10_dp)
end block
! replay
block
   type(cerebro_t), target :: ce
   call ce%replaydata(day1, tf_weeks)
   call ce%addstrategy(replay_sma())
   call ce%run()
   s => ce%strategy()
   select type (s)
   type is (replay_sma)
      call check('replay_w.orders', s%onotes, atol=1.0e-9_dp, rtol=1.0e-12_dp)
      call check('replay_w.seen', s%seen, atol=1.0e-9_dp, rtol=1.0e-13_dp)
   end select
   call check('replay_w.value', s%hist_value, atol=1.0e-9_dp, rtol=1.0e-12_dp)
end block
block
   type(cerebro_t), target :: ce
   call ce%replaydata(m5, tf_days)
   call ce%addstrategy(replay_ema())
   call ce%run()
   s => ce%strategy()
   select type (s)
   type is (replay_ema)
      call check('replay_d.orders', s%onotes, atol=1.0e-9_dp, rtol=1.0e-12_dp)
      call check('replay_d.seen', s%seen, atol=1.0e-9_dp, rtol=1.0e-13_dp)
   end select
   call check('replay_d.value', s%hist_value, atol=1.0e-9_dp, rtol=1.0e-12_dp)
end block
end subroutine stage2

subroutine chk_feed(name, d)
character(len=*), intent(in) :: name
type(data_feed), intent(in) :: d
call check(name//'.dt', d%v_dt, atol=1.0e-9_dp, rtol=0.0_dp)
call check(name//'.o', d%v_open, atol=1.0e-9_dp, rtol=0.0_dp)
call check(name//'.h', d%v_high, atol=1.0e-9_dp, rtol=0.0_dp)
call check(name//'.l', d%v_low, atol=1.0e-9_dp, rtol=0.0_dp)
call check(name//'.c', d%v_close, atol=1.0e-9_dp, rtol=0.0_dp)
call check(name//'.v', d%v_volume, atol=1.0e-9_dp, rtol=0.0_dp)
end subroutine chk_feed

end program test_backtrader
