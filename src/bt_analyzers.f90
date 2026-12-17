!> Analyzers (backtrader's analyzers): returns by period, drawdowns, Sharpe ratio,
!> SQN, VWR, Calmar, period statistics, trade analysis, transactions, positions,
!> leverage, log returns and PyFolio's series. Results are components of each type.
module bt_analyzers
use bt_base
use bt_feed
use bt_broker
use bt_strategy
implicit none
private
public :: time_return, annual_return, drawdown_an, time_drawdown, returns_an, sqn_an, &
   sharpe_ratio, vwr_an, calmar_an, period_stats, trade_analyzer, transactions_an, &
   positions_value, gross_leverage, log_returns_rolling, pyfolio_an, wl_stats, len_stats, &
   tf_hook_start, tf_hook_prenext, tf_hook_nextstart, tf_hook_next

!> returns by period (TimeReturn): keys (period date numbers) and returns
type, extends(timeframe_analyzer_t) :: time_return
   integer :: data = 0                    !< a data feed's returns instead of the portfolio's
   logical :: firstopen = .true., fund = .false., has_fund = .false.
   real(kind=dp) :: value_start = 0, lastvalue = 0, value_ = 0
   logical :: has_lastvalue = .false.
   real(kind=dp), allocatable :: keys(:), rets(:)
contains
   procedure :: start => tr_start
   procedure :: notify_fund => tr_notify_fund
   procedure :: on_dt_over => tr_on_dt_over
   procedure :: next => tr_next
end type time_return

!> returns by year from the broker's values (AnnualReturn)
type, extends(analyzer_t) :: annual_return
   integer, allocatable :: years(:)
   real(kind=dp), allocatable :: rets(:)
contains
   procedure :: stop => ar_stop
end type annual_return

!> drawdown (DrawDown): current and maximum, in percent, money and bars
type, extends(analyzer_t) :: drawdown_an
   logical :: fund = .false., has_fund = .false.
   real(kind=dp) :: len = 0, drawdown = 0, moneydown = 0, max_len = 0, max_drawdown = 0, &
      max_moneydown = 0, maxvalue = 0, value_ = 0
contains
   procedure :: start => dd_start
   procedure :: notify_fund => dd_notify_fund
   procedure :: next => dd_next
end type drawdown_an

!> drawdown on period values (TimeDrawDown)
type, extends(timeframe_analyzer_t) :: time_drawdown
   logical :: fund = .false., has_fund = .false.
   real(kind=dp) :: dd = 0, maxdd = 0, peak = 0
   integer :: maxddlen = 0, ddlen = 0
   real(kind=dp) :: maxdrawdown = 0
   integer :: maxdrawdownperiod = 0
contains
   procedure :: start => tdd_start
   procedure :: on_dt_over => tdd_on_dt_over
   procedure :: stop => tdd_stop
end type time_drawdown

!> total, average and annualized log returns (Returns)
type, extends(timeframe_analyzer_t) :: returns_an
   real(kind=dp) :: tann = 0
   logical :: fund = .false., has_fund = .false.
   real(kind=dp) :: value_start = 0, value_end = 0, rtot = 0, ravg = 0, rnorm = 0, rnorm100 = 0
   integer :: tcount = 0
contains
   procedure :: start => ret_start
   procedure :: stop => ret_stop
   procedure :: on_dt_over => ret_on_dt_over
end type returns_an

!> the system quality number of closed trades (SQN); NaN for None
type, extends(analyzer_t) :: sqn_an
   real(kind=dp), allocatable :: pnl(:)
   real(kind=dp) :: sqn = 0
   integer :: trades = 0
contains
   procedure :: start => sqn_start
   procedure :: notify_trade => sqn_notify_trade
   procedure :: stop => sqn_stop
end type sqn_an

!> the Sharpe ratio (SharpeRatio; annualize for SharpeRatio_A); NaN for None
type, extends(analyzer_t) :: sharpe_ratio
   integer :: timeframe = tf_years, compression = 1
   real(kind=dp) :: riskfreerate = 0.01_dp, factor = 0, daysfactor = 0
   logical :: convertrate = .true., annualize = .false., stddev_sample = .false., &
      legacyannual = .false., fund = .false., has_fund = .false.
   real(kind=dp) :: sharperatio = 0
   type(time_return) :: tr
   type(annual_return) :: anret
contains
   procedure :: hook_start => sr_hook_start
   procedure :: hook_prenext => sr_hook_prenext
   procedure :: hook_nextstart => sr_hook_nextstart
   procedure :: hook_next => sr_hook_next
   procedure :: hook_stop => sr_hook_stop
   procedure :: hook_notify_fund => sr_hook_notify_fund
end type sharpe_ratio

!> the variability-weighted return (VWR)
type, extends(timeframe_analyzer_t) :: vwr_an
   real(kind=dp) :: tann = 0, tau = 0.2_dp, sdev_max = 2.0_dp
   logical :: fund = .false., has_fund = .false.
   real(kind=dp), allocatable :: pis(:), pns(:)
   logical, allocatable :: pn_set(:)
   real(kind=dp) :: vwr = 0
   type(returns_an) :: returns
contains
   procedure :: start => vwr_start
   procedure :: stop => vwr_stop
   procedure :: notify_fund => vwr_notify_fund
   procedure :: on_dt_over => vwr_on_dt_over
   procedure :: hook_start => vwr_hook_start
   procedure :: hook_prenext => vwr_hook_prenext
   procedure :: hook_nextstart => vwr_hook_nextstart
   procedure :: hook_next => vwr_hook_next
   procedure :: hook_stop => vwr_hook_stop
   procedure :: hook_notify_fund => vwr_hook_notify_fund
end type vwr_an

!> the Calmar ratio by period (Calmar): keys and values
type, extends(timeframe_analyzer_t) :: calmar_an
   integer :: period = 36
   logical :: fund = .false., has_fund = .false.
   real(kind=dp) :: mdd = 0, calmar = 0
   real(kind=dp), allocatable :: values(:), keys(:), rets(:)
   type(time_drawdown) :: maxdd
contains
   procedure :: start => calmar_start
   procedure :: on_dt_over => calmar_on_dt_over
   procedure :: stop => calmar_stop
   procedure :: hook_start => calmar_hook_start
   procedure :: hook_prenext => calmar_hook_prenext
   procedure :: hook_nextstart => calmar_hook_nextstart
   procedure :: hook_next => calmar_hook_next
   procedure :: hook_stop => calmar_hook_stop
end type calmar_an

!> statistics of the returns by period (PeriodStats)
type, extends(analyzer_t) :: period_stats
   integer :: timeframe = tf_years, compression = 1
   logical :: zeroispos = .false.
   real(kind=dp) :: average = 0, stddev = 0, best = 0, worst = 0
   integer :: positive = 0, negative = 0, nochange = 0
   type(time_return) :: tr
contains
   procedure :: hook_start => ps_hook_start
   procedure :: hook_prenext => ps_hook_prenext
   procedure :: hook_nextstart => ps_hook_nextstart
   procedure :: hook_next => ps_hook_next
   procedure :: hook_stop => ps_hook_stop
   procedure :: hook_notify_fund => ps_hook_notify_fund
end type period_stats

!> totals, averages and extremes of won and lost trades
type :: wl_stats
   real(kind=dp) :: total = 0, pnl_total = 0, pnl_average = 0, pnl_max = 0
end type wl_stats

!> statistics of trade lengths in bars
type :: len_stats
   real(kind=dp) :: total = 0, average = 0, max = 0, min = 0
end type len_stats

!> the analysis of trades (TradeAnalyzer); a min of 0 stands for "not yet set",
!> as backtrader's (x or MAXINT) does
type, extends(analyzer_t) :: trade_analyzer
   integer :: total_total = 0, total_open = 0, total_closed = 0
   integer :: streak_won_current = 0, streak_won_longest = 0, streak_lost_current = 0, &
      streak_lost_longest = 0
   real(kind=dp) :: pnl_gross_total = 0, pnl_gross_average = 0, pnl_net_total = 0, &
      pnl_net_average = 0
   type(wl_stats) :: won, lost
   ! long and short: totals, pnl and won/lost counts and pnl
   real(kind=dp) :: long_total = 0, long_pnl_total = 0, long_pnl_average = 0, long_won = 0, &
      long_lost = 0, short_total = 0, short_pnl_total = 0, short_pnl_average = 0, short_won = 0, &
      short_lost = 0
   type(wl_stats) :: long_pnl_won, long_pnl_lost, short_pnl_won, short_pnl_lost
   type(len_stats) :: len, len_won, len_lost, len_long, len_short, len_long_won, len_long_lost, &
      len_short_won, len_short_lost
contains
   procedure :: notify_trade => ta_notify_trade
end type trade_analyzer

!> the positions at each bar (Transactions): date numbers, sizes, prices, data
!> feeds and values (-size * price)
type, extends(analyzer_t) :: transactions_an
   real(kind=dp), allocatable :: dt(:), size(:), price(:), value(:)
   integer, allocatable :: data(:)
   real(kind=dp), allocatable :: psize(:), pprice(:)
   logical, allocatable :: touched(:)
contains
   procedure :: start => tx_start
   procedure :: notify_order => tx_notify_order
   procedure :: next => tx_next
end type transactions_an

!> the value of each data feed's position (and the cash) at each bar (PositionsValue)
type, extends(analyzer_t) :: positions_value
   logical :: cash = .false.
   real(kind=dp), allocatable :: dt(:), values(:, :)     !< (bars, data feeds [+ cash])
contains
   procedure :: start => pv_start
   procedure :: next => pv_next
end type positions_value

!> the gross leverage at each bar (GrossLeverage): (value - cash) / value
type, extends(analyzer_t) :: gross_leverage
   logical :: fund = .false., has_fund = .false.
   real(kind=dp) :: cash_ = 0, value_ = 0
   real(kind=dp), allocatable :: dt(:), lev(:)
contains
   procedure :: start => gl_start
   procedure :: notify_fund => gl_notify_fund
   procedure :: next => gl_next
end type gross_leverage

!> rolling log returns over compression periods (LogReturnsRolling)
type, extends(timeframe_analyzer_t) :: log_returns_rolling
   logical :: fund = .false., has_fund = .false.
   real(kind=dp) :: lastvalue = 0, value_ = 0
   real(kind=dp), allocatable :: values(:), keys(:), rets(:)
contains
   procedure :: start => lrr_start
   procedure :: notify_fund => lrr_notify_fund
   procedure :: on_dt_over => lrr_on_dt_over
   procedure :: next => lrr_next
end type log_returns_rolling

!> the series PyFolio uses (PyFolio): daily returns, position values with cash,
!> transactions and gross leverage
type, extends(analyzer_t) :: pyfolio_an
   integer :: timeframe = tf_days, compression = 1
   type(time_return) :: returns
   type(positions_value) :: positions
   type(transactions_an) :: transactions
   type(gross_leverage) :: gross_lev
contains
   procedure :: hook_start => pf_hook_start
   procedure :: hook_prenext => pf_hook_prenext
   procedure :: hook_nextstart => pf_hook_nextstart
   procedure :: hook_next => pf_hook_next
   procedure :: hook_stop => pf_hook_stop
   procedure :: hook_notify_order => pf_hook_notify_order
   procedure :: hook_notify_fund => pf_hook_notify_fund
end type pyfolio_an

contains

! ------------------------------------------------ timeframe hooks for children

subroutine tf_hook_start(self)
class(timeframe_analyzer_t), intent(inout) :: self
if (self%timeframe == 0) self%timeframe = self%strategy%datas(1)%timeframe
if (self%compression == 0) self%compression = self%strategy%datas(1)%compression
call self%get_dt_cmpkey(1.0_dp, self%dtcmp, self%dtkey)
self%has_dtcmp = self%timeframe /= tf_notimeframe
call self%start()
end subroutine tf_hook_start

subroutine tf_hook_prenext(self)
class(timeframe_analyzer_t), intent(inout) :: self
if (self%dt_over()) call self%on_dt_over()
if (self%doprenext) call self%prenext()
end subroutine tf_hook_prenext

subroutine tf_hook_nextstart(self)
class(timeframe_analyzer_t), intent(inout) :: self
if (self%dt_over() .or. .not. self%doprenext) call self%on_dt_over()
call self%nextstart()
end subroutine tf_hook_nextstart

subroutine tf_hook_next(self)
class(timeframe_analyzer_t), intent(inout) :: self
if (self%dt_over()) call self%on_dt_over()
call self%next()
end subroutine tf_hook_next

logical function fundmode(strategy, has_fund, fund)
class(strategy_t), intent(in) :: strategy
logical, intent(in) :: has_fund, fund
if (has_fund) then
   fundmode = fund
else
   fundmode = strategy%broker%fundmode
end if
end function fundmode

! ------------------------------------------------ TimeReturn

subroutine tr_start(self)
class(time_return), intent(inout) :: self
self%value_start = 0
self%has_lastvalue = .false.
if (self%data == 0) then
   if (.not. fundmode(self%strategy, self%has_fund, self%fund)) then
      self%lastvalue = self%strategy%broker%get_value()
   else
      self%lastvalue = self%strategy%broker%fundval
   end if
   self%has_lastvalue = .true.
end if
allocate (self%keys(0), self%rets(0))
end subroutine tr_start

subroutine tr_notify_fund(self, cash, value, fundvalue, shares)
class(time_return), intent(inout) :: self
real(kind=dp), intent(in) :: cash, value, fundvalue, shares
if (self%data /= 0) then
   self%value_ = self%strategy%datas(self%data)%close()
else if (.not. fundmode(self%strategy, self%has_fund, self%fund)) then
   self%value_ = value
else
   self%value_ = fundvalue
end if
if (.false.) print *, cash, shares
end subroutine tr_notify_fund

subroutine tr_on_dt_over(self)
class(time_return), intent(inout) :: self
if (self%data == 0 .or. self%has_lastvalue) then
   self%value_start = self%lastvalue
else if (self%firstopen) then
   self%value_start = self%strategy%datas(self%data)%open()
else
   self%value_start = self%strategy%datas(self%data)%close()
end if
end subroutine tr_on_dt_over

subroutine tr_next(self)
class(time_return), intent(inout) :: self
real(kind=dp) :: r
integer :: k
r = (self%value_/self%value_start) - 1.0_dp
k = findloc(self%keys, self%dtkey, dim=1)
if (k == 0) then
   self%keys = [self%keys, self%dtkey]
   self%rets = [self%rets, r]
else
   self%rets(k) = r
end if
self%lastvalue = self%value_
self%has_lastvalue = .true.
end subroutine tr_next

! ------------------------------------------------ AnnualReturn

subroutine ar_stop(self)
class(annual_return), intent(inout) :: self
integer :: i, cur_year, y, m, d, hh, mm, ss, us, n, nv
real(kind=dp) :: value_start, value_cur, value_end, r
allocate (self%years(0), self%rets(0))
cur_year = -1
value_start = 0; value_cur = 0; value_end = 0
n = self%strategy%datas(1)%len()
nv = size(self%strategy%hist_value)
do i = n - 1, 0, -1
   call num2date(self%strategy%datas(1)%datetime(-i), y, m, d, hh, mm, ss, us)
   value_cur = self%strategy%hist_value(nv - i)
   if (y > cur_year) then
      if (cur_year >= 0) then
         r = (value_end/value_start) - 1.0_dp
         self%rets = [self%rets, r]
         self%years = [self%years, cur_year]
         value_start = value_end
      else
         value_start = value_cur
      end if
      cur_year = y
   end if
   value_end = value_cur
end do
if (findloc(self%years, cur_year, dim=1) == 0) then
   r = (value_end/value_start) - 1.0_dp
   self%rets = [self%rets, r]
   self%years = [self%years, cur_year]
end if
end subroutine ar_stop

! ------------------------------------------------ DrawDown

subroutine dd_start(self)
class(drawdown_an), intent(inout) :: self
self%maxvalue = neg_inf()
end subroutine dd_start

subroutine dd_notify_fund(self, cash, value, fundvalue, shares)
class(drawdown_an), intent(inout) :: self
real(kind=dp), intent(in) :: cash, value, fundvalue, shares
if (.not. fundmode(self%strategy, self%has_fund, self%fund)) then
   self%value_ = value
   self%maxvalue = max(self%maxvalue, value)
else
   self%value_ = fundvalue
   self%maxvalue = max(self%maxvalue, fundvalue)
end if
if (.false.) print *, cash, shares
end subroutine dd_notify_fund

subroutine dd_next(self)
class(drawdown_an), intent(inout) :: self
self%moneydown = self%maxvalue - self%value_
self%drawdown = 100.0_dp*self%moneydown/self%maxvalue
self%max_moneydown = max(self%max_moneydown, self%moneydown)
self%max_drawdown = max(self%max_drawdown, self%drawdown)
if (self%drawdown /= 0) then
   self%len = self%len + 1
else
   self%len = 0
end if
self%max_len = max(self%max_len, self%len)
end subroutine dd_next

! ------------------------------------------------ TimeDrawDown

subroutine tdd_start(self)
class(time_drawdown), intent(inout) :: self
self%dd = 0; self%maxdd = 0; self%maxddlen = 0; self%ddlen = 0
self%peak = neg_inf()
end subroutine tdd_start

subroutine tdd_on_dt_over(self)
class(time_drawdown), intent(inout) :: self
real(kind=dp) :: value
if (.not. fundmode(self%strategy, self%has_fund, self%fund)) then
   value = self%strategy%broker%get_value()
else
   value = self%strategy%broker%fundval
end if
if (value > self%peak) then
   self%peak = value
   self%ddlen = 0
end if
self%dd = 100.0_dp*(self%peak - value)/self%peak
if (self%dd /= 0) self%ddlen = self%ddlen + 1
self%maxdd = max(self%maxdd, self%dd)
self%maxddlen = max(self%maxddlen, self%ddlen)
end subroutine tdd_on_dt_over

subroutine tdd_stop(self)
class(time_drawdown), intent(inout) :: self
self%maxdrawdown = self%maxdd
self%maxdrawdownperiod = self%maxddlen
end subroutine tdd_stop

! ------------------------------------------------ Returns

real(kind=dp) function tann_of(tf)
integer, intent(in) :: tf
select case (tf)
case (tf_days); tann_of = 252
case (tf_weeks); tann_of = 52
case (tf_months); tann_of = 12
case (tf_years); tann_of = 1
case default; tann_of = 0
end select
end function tann_of

subroutine ret_start(self)
class(returns_an), intent(inout) :: self
if (.not. fundmode(self%strategy, self%has_fund, self%fund)) then
   self%value_start = self%strategy%broker%get_value()
else
   self%value_start = self%strategy%broker%fundval
end if
self%tcount = 0
end subroutine ret_start

subroutine ret_stop(self)
class(returns_an), intent(inout) :: self
real(kind=dp) :: nlrtot, tann
if (.not. fundmode(self%strategy, self%has_fund, self%fund)) then
   self%value_end = self%strategy%broker%get_value()
else
   self%value_end = self%strategy%broker%fundval
end if
if (self%value_start == 0) then
   self%rtot = neg_inf()
else
   nlrtot = self%value_end/self%value_start
   if (nlrtot < 0) then
      self%rtot = neg_inf()
   else
      self%rtot = log(nlrtot)
   end if
end if
self%ravg = self%rtot/self%tcount
tann = self%tann
if (tann == 0) tann = tann_of(self%timeframe)
if (tann == 0) then
   tann = tann_of(self%strategy%datas(1)%timeframe)
   if (tann == 0) tann = 1
end if
if (self%ravg > neg_inf()) then
   self%rnorm = expm1(self%ravg*tann)
else
   self%rnorm = self%ravg
end if
self%rnorm100 = self%rnorm*100.0_dp
end subroutine ret_stop

subroutine ret_on_dt_over(self)
class(returns_an), intent(inout) :: self
self%tcount = self%tcount + 1
end subroutine ret_on_dt_over

!> exp(x) - 1, accurate for small x (math.expm1)
real(kind=dp) function expm1(x)
real(kind=dp), intent(in) :: x
real(kind=dp) :: u
u = exp(x)
if (u == 1.0_dp) then
   expm1 = x
else if (u - 1.0_dp == -1.0_dp) then
   expm1 = -1.0_dp
else
   expm1 = (u - 1.0_dp)*x/log(u)
end if
end function expm1

! ------------------------------------------------ SQN

subroutine sqn_start(self)
class(sqn_an), intent(inout) :: self
allocate (self%pnl(0))
self%trades = 0
end subroutine sqn_start

subroutine sqn_notify_trade(self, trade)
class(sqn_an), intent(inout) :: self
type(trade_t), intent(in) :: trade
if (trade%status == trade_closed) then
   self%pnl = [self%pnl, trade%pnlcomm]
   self%trades = self%trades + 1
end if
end subroutine sqn_notify_trade

subroutine sqn_stop(self)
class(sqn_an), intent(inout) :: self
real(kind=dp) :: av, sd
if (self%trades > 1) then
   av = average(self%pnl)
   sd = standarddev(self%pnl)
   if (sd == 0) then
      self%sqn = nan()
   else
      self%sqn = sqrt(real(size(self%pnl), dp))*av/sd
   end if
else
   self%sqn = 0
end if
end subroutine sqn_stop

! ------------------------------------------------ SharpeRatio

subroutine sr_hook_start(self)
class(sharpe_ratio), intent(inout) :: self
if (self%legacyannual) then
   self%anret%strategy => self%strategy
   call self%anret%hook_start()
else
   self%tr%strategy => self%strategy
   self%tr%timeframe = self%timeframe
   self%tr%compression = self%compression
   self%tr%has_fund = self%has_fund
   self%tr%fund = self%fund
   call tf_hook_start(self%tr)
end if
call self%start()
end subroutine sr_hook_start

subroutine sr_hook_prenext(self)
class(sharpe_ratio), intent(inout) :: self
if (self%legacyannual) then
   call self%anret%hook_prenext()
else
   call tf_hook_prenext(self%tr)
end if
call self%prenext()
end subroutine sr_hook_prenext

subroutine sr_hook_nextstart(self)
class(sharpe_ratio), intent(inout) :: self
if (self%legacyannual) then
   call self%anret%hook_nextstart()
else
   call tf_hook_nextstart(self%tr)
end if
call self%nextstart()
end subroutine sr_hook_nextstart

subroutine sr_hook_next(self)
class(sharpe_ratio), intent(inout) :: self
if (self%legacyannual) then
   call self%anret%hook_next()
else
   call tf_hook_next(self%tr)
end if
call self%next()
end subroutine sr_hook_next

subroutine sr_hook_notify_fund(self, cash, value, fundvalue, shares)
class(sharpe_ratio), intent(inout) :: self
real(kind=dp), intent(in) :: cash, value, fundvalue, shares
if (.not. self%legacyannual) call self%tr%hook_notify_fund(cash, value, fundvalue, shares)
call self%notify_fund(cash, value, fundvalue, shares)
end subroutine sr_hook_notify_fund

subroutine sr_hook_stop(self)
class(sharpe_ratio), intent(inout) :: self
real(kind=dp) :: rate, factor, ret_free_avg, retdev, ratio
real(kind=dp), allocatable :: returns(:), ret_free(:)
integer :: lrets
logical :: has_factor
if (self%legacyannual) then
   call self%anret%hook_stop()
else
   call self%tr%hook_stop()
end if
call self%stop()
if (self%legacyannual) then
   rate = self%riskfreerate
   ret_free = self%anret%rets - rate
   self%sharperatio = average(ret_free)/standarddev(self%anret%rets)
   return
end if
returns = self%tr%rets
rate = self%riskfreerate
has_factor = .false.
if (self%timeframe == tf_days .and. self%daysfactor /= 0) then
   factor = self%daysfactor
   has_factor = .true.
else if (self%factor /= 0) then
   factor = self%factor
   has_factor = .true.
else if (tann_of(self%timeframe) /= 0) then
   factor = tann_of(self%timeframe)
   has_factor = .true.
end if
if (has_factor) then
   if (self%convertrate) then
      rate = (1.0_dp + rate)**(1.0_dp/factor) - 1.0_dp
   else
      returns = (1.0_dp + returns)**factor - 1.0_dp
   end if
end if
lrets = size(returns) - merge(1, 0, self%stddev_sample)
if (lrets /= 0) then
   ret_free = returns - rate
   ret_free_avg = average(ret_free)
   retdev = standarddev(ret_free, ret_free_avg, self%stddev_sample)
   if (retdev == 0 .or. is_nan(retdev)) then
      ratio = nan()
   else
      ratio = ret_free_avg/retdev
      if (has_factor .and. self%convertrate .and. self%annualize) ratio = sqrt(factor)*ratio
   end if
else
   ratio = nan()
end if
self%sharperatio = ratio
end subroutine sr_hook_stop

! ------------------------------------------------ VWR

subroutine vwr_start(self)
class(vwr_an), intent(inout) :: self
if (.not. fundmode(self%strategy, self%has_fund, self%fund)) then
   self%pis = [self%strategy%broker%get_value()]
else
   self%pis = [self%strategy%broker%fundval]
end if
self%pns = [0.0_dp]
self%pn_set = [.false.]
end subroutine vwr_start

subroutine vwr_notify_fund(self, cash, value, fundvalue, shares)
class(vwr_an), intent(inout) :: self
real(kind=dp), intent(in) :: cash, value, fundvalue, shares
if (.not. fundmode(self%strategy, self%has_fund, self%fund)) then
   self%pns(size(self%pns)) = value
else
   self%pns(size(self%pns)) = fundvalue
end if
self%pn_set(size(self%pn_set)) = .true.
if (.false.) print *, cash, shares
end subroutine vwr_notify_fund

subroutine vwr_on_dt_over(self)
class(vwr_an), intent(inout) :: self
self%pis = [self%pis, self%pns(size(self%pns))]
self%pns = [self%pns, 0.0_dp]
self%pn_set = [self%pn_set, .false.]
end subroutine vwr_on_dt_over

subroutine vwr_stop(self)
class(vwr_an), intent(inout) :: self
real(kind=dp), allocatable :: dts(:)
real(kind=dp) :: ravg, rnorm100, sdev_p
integer :: n, k
if (.not. self%pn_set(size(self%pn_set))) then
   self%pis = self%pis(:size(self%pis) - 1)
   self%pns = self%pns(:size(self%pns) - 1)
end if
ravg = self%returns%ravg
rnorm100 = self%returns%rnorm100
n = min(size(self%pis), size(self%pns))
allocate (dts(n))
do k = 1, n
   dts(k) = self%pns(k)/(self%pis(k)*exp(ravg*k)) - 1.0_dp
end do
sdev_p = standarddev(dts, bessel=.true.)
self%vwr = rnorm100*(1.0_dp - (sdev_p/self%sdev_max)**self%tau)
end subroutine vwr_stop

subroutine vwr_hook_start(self)
class(vwr_an), intent(inout) :: self
if (self%timeframe == 0) self%timeframe = self%strategy%datas(1)%timeframe
if (self%compression == 0) self%compression = self%strategy%datas(1)%compression
call self%get_dt_cmpkey(1.0_dp, self%dtcmp, self%dtkey)
self%has_dtcmp = self%timeframe /= tf_notimeframe
self%returns%strategy => self%strategy
self%returns%timeframe = self%timeframe
self%returns%compression = self%compression
self%returns%tann = self%tann
call tf_hook_start(self%returns)
call self%start()
end subroutine vwr_hook_start

subroutine vwr_hook_prenext(self)
class(vwr_an), intent(inout) :: self
call tf_hook_prenext(self%returns)
call tf_hook_prenext(self)
end subroutine vwr_hook_prenext

subroutine vwr_hook_nextstart(self)
class(vwr_an), intent(inout) :: self
call tf_hook_nextstart(self%returns)
call tf_hook_nextstart(self)
end subroutine vwr_hook_nextstart

subroutine vwr_hook_next(self)
class(vwr_an), intent(inout) :: self
call tf_hook_next(self%returns)
call tf_hook_next(self)
end subroutine vwr_hook_next

subroutine vwr_hook_stop(self)
class(vwr_an), intent(inout) :: self
call self%returns%hook_stop()
call self%stop()
end subroutine vwr_hook_stop

subroutine vwr_hook_notify_fund(self, cash, value, fundvalue, shares)
class(vwr_an), intent(inout) :: self
real(kind=dp), intent(in) :: cash, value, fundvalue, shares
call self%returns%hook_notify_fund(cash, value, fundvalue, shares)
call self%notify_fund(cash, value, fundvalue, shares)
end subroutine vwr_hook_notify_fund

! ------------------------------------------------ Calmar

subroutine calmar_start(self)
class(calmar_an), intent(inout) :: self
self%mdd = neg_inf()
allocate (self%values(self%period))
self%values = nan()
call push_value(self)
allocate (self%keys(0), self%rets(0))
end subroutine calmar_start

subroutine push_value(self)
class(calmar_an), intent(inout) :: self
real(kind=dp) :: v
if (.not. fundmode(self%strategy, self%has_fund, self%fund)) then
   v = self%strategy%broker%get_value()
else
   v = self%strategy%broker%fundval
end if
self%values = [self%values(2:), v]
end subroutine push_value

subroutine calmar_on_dt_over(self)
class(calmar_an), intent(inout) :: self
real(kind=dp) :: rann, mdd
integer :: k
self%mdd = max(self%mdd, self%maxdd%maxdd)
call push_value(self)
rann = log(self%values(size(self%values))/self%values(1))/size(self%values)
mdd = self%mdd
if (mdd == 0) mdd = pos_inf()
self%calmar = rann/mdd
k = findloc(self%keys, self%dtkey, dim=1)
if (k == 0) then
   self%keys = [self%keys, self%dtkey]
   self%rets = [self%rets, self%calmar]
else
   self%rets(k) = self%calmar
end if
end subroutine calmar_on_dt_over

subroutine calmar_stop(self)
class(calmar_an), intent(inout) :: self
call self%on_dt_over()
end subroutine calmar_stop

subroutine calmar_hook_start(self)
class(calmar_an), intent(inout) :: self
if (self%timeframe == 0) self%timeframe = tf_months
if (self%compression == 0) self%compression = self%strategy%datas(1)%compression
call self%get_dt_cmpkey(1.0_dp, self%dtcmp, self%dtkey)
self%has_dtcmp = .true.
self%maxdd%strategy => self%strategy
self%maxdd%timeframe = self%timeframe
self%maxdd%compression = self%compression
call tf_hook_start(self%maxdd)
call self%start()
end subroutine calmar_hook_start

subroutine calmar_hook_prenext(self)
class(calmar_an), intent(inout) :: self
call tf_hook_prenext(self%maxdd)
call tf_hook_prenext(self)
end subroutine calmar_hook_prenext

subroutine calmar_hook_nextstart(self)
class(calmar_an), intent(inout) :: self
call tf_hook_nextstart(self%maxdd)
call tf_hook_nextstart(self)
end subroutine calmar_hook_nextstart

subroutine calmar_hook_next(self)
class(calmar_an), intent(inout) :: self
call tf_hook_next(self%maxdd)
call tf_hook_next(self)
end subroutine calmar_hook_next

subroutine calmar_hook_stop(self)
class(calmar_an), intent(inout) :: self
call self%maxdd%hook_stop()
call self%stop()
end subroutine calmar_hook_stop

! ------------------------------------------------ PeriodStats

subroutine ps_hook_start(self)
class(period_stats), intent(inout) :: self
self%tr%strategy => self%strategy
self%tr%timeframe = self%timeframe
self%tr%compression = self%compression
call tf_hook_start(self%tr)
call self%start()
end subroutine ps_hook_start

subroutine ps_hook_prenext(self)
class(period_stats), intent(inout) :: self
call tf_hook_prenext(self%tr)
call self%prenext()
end subroutine ps_hook_prenext

subroutine ps_hook_nextstart(self)
class(period_stats), intent(inout) :: self
call tf_hook_nextstart(self%tr)
call self%nextstart()
end subroutine ps_hook_nextstart

subroutine ps_hook_next(self)
class(period_stats), intent(inout) :: self
call tf_hook_next(self%tr)
call self%next()
end subroutine ps_hook_next

subroutine ps_hook_notify_fund(self, cash, value, fundvalue, shares)
class(period_stats), intent(inout) :: self
real(kind=dp), intent(in) :: cash, value, fundvalue, shares
call self%tr%hook_notify_fund(cash, value, fundvalue, shares)
call self%notify_fund(cash, value, fundvalue, shares)
end subroutine ps_hook_notify_fund

subroutine ps_hook_stop(self)
class(period_stats), intent(inout) :: self
real(kind=dp), allocatable :: t(:)
integer :: k
call self%tr%hook_stop()
call self%stop()
t = self%tr%rets
self%positive = 0; self%negative = 0; self%nochange = 0
do k = 1, size(t)
   if (t(k) > 0) then
      self%positive = self%positive + 1
   else if (t(k) < 0) then
      self%negative = self%negative + 1
   else if (self%zeroispos) then
      if (t(k) == 0) self%positive = self%positive + 1
   else
      if (t(k) == 0) self%nochange = self%nochange + 1
   end if
end do
self%average = average(t)
self%stddev = standarddev(t, self%average)
self%best = maxval(t)
self%worst = minval(t)
end subroutine ps_hook_stop

! ------------------------------------------------ TradeAnalyzer

subroutine ta_notify_trade(self, trade)
class(trade_analyzer), intent(inout) :: self
type(trade_t), intent(in) :: trade
real(kind=dp) :: won, lost, tlong, tshort, pnlcomm, barlen, b2
if (trade%justopened) then
   self%total_total = self%total_total + 1
   self%total_open = self%total_open + 1
   return
end if
if (trade%status /= trade_closed) return
won = merge(1.0_dp, 0.0_dp, trade%pnlcomm >= 0)
lost = 1 - won
tlong = merge(1.0_dp, 0.0_dp, trade%long)
tshort = 1 - tlong
self%total_open = self%total_open - 1
self%total_closed = self%total_closed + 1
self%streak_won_current = self%streak_won_current*nint(won) + nint(won)
self%streak_won_longest = max(self%streak_won_longest, self%streak_won_current)
self%streak_lost_current = self%streak_lost_current*nint(lost) + nint(lost)
self%streak_lost_longest = max(self%streak_lost_longest, self%streak_lost_current)
self%pnl_gross_total = self%pnl_gross_total + trade%pnl
self%pnl_gross_average = self%pnl_gross_total/self%total_closed
self%pnl_net_total = self%pnl_net_total + trade%pnlcomm
self%pnl_net_average = self%pnl_net_total/self%total_closed
call wl(self%won, won, max_=.true.)
call wl(self%lost, lost, max_=.false.)
! long and short
call ls_side(self%long_total, self%long_pnl_total, self%long_pnl_average, self%long_won, &
   self%long_lost, self%long_pnl_won, self%long_pnl_lost, tlong)
call ls_side(self%short_total, self%short_pnl_total, self%short_pnl_average, self%short_won, &
   self%short_lost, self%short_pnl_won, self%short_pnl_lost, tshort)
! lengths
barlen = trade%barlen
self%len%total = self%len%total + barlen
self%len%average = self%len%total/self%total_closed
self%len%max = max(self%len%max, barlen)
self%len%min = min(or_maxint(self%len%min), barlen)
call len_wl(self%len_won, won, self%won%total)
call len_wl(self%len_lost, lost, self%lost%total)
call len_ls(self%len_long, self%len_long_won, self%len_long_lost, tlong, self%long_total, &
   self%long_won, self%long_lost)
call len_ls(self%len_short, self%len_short_won, self%len_short_lost, tshort, self%short_total, &
   self%short_won, self%short_lost)
contains
real(kind=dp) function or_maxint(x)
real(kind=dp), intent(in) :: x
or_maxint = x
if (x == 0) or_maxint = real(huge(1_int64), dp)
end function or_maxint
real(kind=dp) function or_one(x)
real(kind=dp), intent(in) :: x
or_one = x
if (x == 0) or_one = 1.0_dp
end function or_one
subroutine wl(s, w, max_)
type(wl_stats), intent(inout) :: s
real(kind=dp), intent(in) :: w
logical, intent(in) :: max_
s%total = s%total + w
pnlcomm = trade%pnlcomm*w
s%pnl_total = s%pnl_total + pnlcomm
s%pnl_average = s%pnl_total/or_one(s%total)
if (max_) then
   s%pnl_max = max(s%pnl_max, pnlcomm)
else
   s%pnl_max = min(s%pnl_max, pnlcomm)
end if
end subroutine wl
subroutine ls_side(total, ptotal, paverage, cwon, clost, pwon, plost, l)
real(kind=dp), intent(inout) :: total, ptotal, paverage, cwon, clost
type(wl_stats), intent(inout) :: pwon, plost
real(kind=dp), intent(in) :: l
total = total + l
ptotal = ptotal + trade%pnlcomm*l
paverage = ptotal/or_one(total)
pnlcomm = trade%pnlcomm*won*l
cwon = cwon + won*l
pwon%pnl_total = pwon%pnl_total + pnlcomm
pwon%pnl_average = pwon%pnl_total/or_one(cwon)
pwon%pnl_max = max(pwon%pnl_max, pnlcomm)
pnlcomm = trade%pnlcomm*lost*l
clost = clost + lost*l
plost%pnl_total = plost%pnl_total + pnlcomm
plost%pnl_average = plost%pnl_total/or_one(clost)
plost%pnl_max = min(plost%pnl_max, pnlcomm)
end subroutine ls_side
subroutine len_wl(s, w, wtotal)
type(len_stats), intent(inout) :: s
real(kind=dp), intent(in) :: w, wtotal
s%total = s%total + barlen*w
s%average = s%total/or_one(wtotal)
s%max = max(s%max, barlen*w)
if (barlen*w /= 0) s%min = min(or_maxint(s%min), barlen*w)
end subroutine len_wl
subroutine len_ls(s, sw, sl, l, ltotal, lwon, llost)
type(len_stats), intent(inout) :: s, sw, sl
real(kind=dp), intent(in) :: l, ltotal, lwon, llost
real(kind=dp) :: bl, m
bl = barlen*l
s%total = s%total + bl
s%average = s%total/or_one(ltotal)
s%max = max(s%max, bl)
m = or_maxint(s%min)
if (bl /= 0) then
   s%min = min(m, bl)
else
   s%min = min(m, m)
end if
b2 = barlen*l*won
sw%total = sw%total + b2
sw%average = sw%total/or_one(lwon)
sw%max = max(sw%max, b2)
m = or_maxint(sw%min)
if (b2 /= 0) then
   sw%min = min(m, b2)
else
   sw%min = m
end if
b2 = barlen*l*lost
sl%total = sl%total + b2
sl%average = sl%total/or_one(llost)
sl%max = max(sl%max, b2)
m = or_maxint(sl%min)
if (b2 /= 0) then
   sl%min = min(m, b2)
else
   sl%min = m
end if
end subroutine len_ls
end subroutine ta_notify_trade

! ------------------------------------------------ Transactions

subroutine tx_start(self)
class(transactions_an), intent(inout) :: self
integer :: n
n = size(self%strategy%datas)
allocate (self%dt(0), self%size(0), self%price(0), self%value(0), self%data(0))
allocate (self%psize(n), self%pprice(n), self%touched(n))
self%psize = 0; self%pprice = 0; self%touched = .false.
end subroutine tx_start

subroutine tx_notify_order(self, order)
class(transactions_an), intent(inout) :: self
type(order_t), intent(in) :: order
type(position_t) :: p
integer :: b, d
if (order%status /= s_partial .and. order%status /= s_completed) return
d = order%data
p%size = self%psize(d)
p%price = self%pprice(d)
do b = order%executed%p1 + 1, order%executed%p2
   call p%update(order%executed%exbits(b)%size, order%executed%exbits(b)%price)
end do
self%psize(d) = p%size
self%pprice(d) = p%price
self%touched(d) = .true.
end subroutine tx_notify_order

subroutine tx_next(self)
class(transactions_an), intent(inout) :: self
integer :: d
do d = 1, size(self%touched)
   if (self%touched(d) .and. self%psize(d) /= 0) then
      self%dt = [self%dt, self%strategy%dt]
      self%size = [self%size, self%psize(d)]
      self%price = [self%price, self%pprice(d)]
      self%data = [self%data, d]
      self%value = [self%value, -self%psize(d)*self%pprice(d)]
   end if
end do
self%psize = 0; self%pprice = 0; self%touched = .false.
end subroutine tx_next

! ------------------------------------------------ PositionsValue

subroutine pv_start(self)
class(positions_value), intent(inout) :: self
allocate (self%dt(0), self%values(0, size(self%strategy%datas) + merge(1, 0, self%cash)))
end subroutine pv_start

subroutine pv_next(self)
class(positions_value), intent(inout) :: self
real(kind=dp), allocatable :: row(:), tmp(:, :)
integer :: d, n
n = size(self%strategy%datas)
allocate (row(n + merge(1, 0, self%cash)))
do d = 1, n
   row(d) = self%strategy%broker%get_value_datas([d])
end do
if (self%cash) row(n + 1) = self%strategy%broker%cash
allocate (tmp(size(self%values, 1) + 1, size(row)))
tmp(1:size(self%values, 1), :) = self%values
tmp(size(tmp, 1), :) = row
call move_alloc(tmp, self%values)
self%dt = [self%dt, self%strategy%dt]
end subroutine pv_next

! ------------------------------------------------ GrossLeverage

subroutine gl_start(self)
class(gross_leverage), intent(inout) :: self
allocate (self%dt(0), self%lev(0))
end subroutine gl_start

subroutine gl_notify_fund(self, cash, value, fundvalue, shares)
class(gross_leverage), intent(inout) :: self
real(kind=dp), intent(in) :: cash, value, fundvalue, shares
self%cash_ = cash
if (.not. fundmode(self%strategy, self%has_fund, self%fund)) then
   self%value_ = value
else
   self%value_ = fundvalue
end if
if (.false.) print *, shares
end subroutine gl_notify_fund

subroutine gl_next(self)
class(gross_leverage), intent(inout) :: self
integer :: k
real(kind=dp) :: dt
dt = self%strategy%datas(1)%datetime()
k = findloc(self%dt, dt, dim=1)
if (k == 0) then
   self%dt = [self%dt, dt]
   self%lev = [self%lev, (self%value_ - self%cash_)/self%value_]
else
   self%lev(k) = (self%value_ - self%cash_)/self%value_
end if
end subroutine gl_next

! ------------------------------------------------ LogReturnsRolling

subroutine lrr_start(self)
class(log_returns_rolling), intent(inout) :: self
allocate (self%values(self%compression))
self%values = nan()
if (.not. fundmode(self%strategy, self%has_fund, self%fund)) then
   self%lastvalue = self%strategy%broker%get_value()
else
   self%lastvalue = self%strategy%broker%fundval
end if
allocate (self%keys(0), self%rets(0))
end subroutine lrr_start

subroutine lrr_notify_fund(self, cash, value, fundvalue, shares)
class(log_returns_rolling), intent(inout) :: self
real(kind=dp), intent(in) :: cash, value, fundvalue, shares
if (.not. fundmode(self%strategy, self%has_fund, self%fund)) then
   self%value_ = value
else
   self%value_ = fundvalue
end if
if (.false.) print *, cash, shares
end subroutine lrr_notify_fund

subroutine lrr_on_dt_over(self)
class(log_returns_rolling), intent(inout) :: self
self%values = [self%values(2:), self%lastvalue]
end subroutine lrr_on_dt_over

subroutine lrr_next(self)
class(log_returns_rolling), intent(inout) :: self
integer :: k
real(kind=dp) :: r
r = log(self%value_/self%values(1))
k = findloc(self%keys, self%dtkey, dim=1)
if (k == 0) then
   self%keys = [self%keys, self%dtkey]
   self%rets = [self%rets, r]
else
   self%rets(k) = r
end if
self%lastvalue = self%value_
end subroutine lrr_next

! ------------------------------------------------ PyFolio

subroutine pf_hook_start(self)
class(pyfolio_an), intent(inout) :: self
self%returns%strategy => self%strategy
self%returns%timeframe = self%timeframe
self%returns%compression = self%compression
self%positions%strategy => self%strategy
self%positions%cash = .true.
self%transactions%strategy => self%strategy
self%gross_lev%strategy => self%strategy
call tf_hook_start(self%returns)
call self%positions%hook_start()
call self%transactions%hook_start()
call self%gross_lev%hook_start()
call self%start()
end subroutine pf_hook_start

subroutine pf_hook_prenext(self)
class(pyfolio_an), intent(inout) :: self
call tf_hook_prenext(self%returns)
call self%positions%hook_prenext()
call self%transactions%hook_prenext()
call self%gross_lev%hook_prenext()
call self%prenext()
end subroutine pf_hook_prenext

subroutine pf_hook_nextstart(self)
class(pyfolio_an), intent(inout) :: self
call tf_hook_nextstart(self%returns)
call self%positions%hook_nextstart()
call self%transactions%hook_nextstart()
call self%gross_lev%hook_nextstart()
call self%nextstart()
end subroutine pf_hook_nextstart

subroutine pf_hook_next(self)
class(pyfolio_an), intent(inout) :: self
call tf_hook_next(self%returns)
call self%positions%hook_next()
call self%transactions%hook_next()
call self%gross_lev%hook_next()
call self%next()
end subroutine pf_hook_next

subroutine pf_hook_stop(self)
class(pyfolio_an), intent(inout) :: self
call self%returns%hook_stop()
call self%positions%hook_stop()
call self%transactions%hook_stop()
call self%gross_lev%hook_stop()
call self%stop()
end subroutine pf_hook_stop

subroutine pf_hook_notify_order(self, order)
class(pyfolio_an), intent(inout) :: self
type(order_t), intent(in) :: order
call self%transactions%hook_notify_order(order)
call self%notify_order(order)
end subroutine pf_hook_notify_order

subroutine pf_hook_notify_fund(self, cash, value, fundvalue, shares)
class(pyfolio_an), intent(inout) :: self
real(kind=dp), intent(in) :: cash, value, fundvalue, shares
call self%returns%hook_notify_fund(cash, value, fundvalue, shares)
call self%gross_lev%hook_notify_fund(cash, value, fundvalue, shares)
call self%notify_fund(cash, value, fundvalue, shares)
end subroutine pf_hook_notify_fund

end module bt_analyzers
