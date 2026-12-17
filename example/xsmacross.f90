!> A moving-average crossover on daily index data (2006) with backtrader's
!> analyzers: the strategy, the broker's commission and the results
module xsmacross_strategy
use backtrader
implicit none
private
public :: sma_cross

type, extends(strategy_t) :: sma_cross
   integer :: fast = 10, slow = 30, cross = 0
contains
   procedure :: init => sma_init
   procedure :: next => sma_next
   procedure :: notify_trade => sma_notify_trade
end type sma_cross

contains

subroutine sma_init(self)
class(sma_cross), intent(inout) :: self
type(line_t) :: c
c = data_line(self%datas(1), 'close')
self%cross = self%add_indicator(bt_crossover(bt_sma(c, self%fast), bt_sma(c, self%slow)))
end subroutine sma_init

subroutine sma_next(self)
class(sma_cross), intent(inout) :: self
if (self%ind(self%cross) > 0) then
   if (self%position_size() /= 0) call self%close_position()
   call self%buy()
else if (self%ind(self%cross) < 0) then
   if (self%position_size() /= 0) call self%close_position()
   call self%sell()
end if
end subroutine sma_next

subroutine sma_notify_trade(self, trade)
class(sma_cross), intent(inout) :: self
type(trade_t), intent(in) :: trade
if (trade%isclosed) print '(a,a,a,a,a,f10.2,a,f10.2)', 'trade ', date_str(trade%dtopen), &
   ' to ', date_str(trade%dtclose), ': gross', trade%pnl, ', net', trade%pnlcomm
if (.false.) print *, self%id
end subroutine sma_notify_trade

end module xsmacross_strategy

program xsmacross
use backtrader
use xsmacross_strategy
implicit none
type(cerebro_t), target :: ce
class(strategy_t), pointer :: s
class(analyzer_t), pointer :: a
call ce%adddata(read_btcsv('data/2006-day-001.txt'), name='index')
call ce%broker%set_cash(100000.0_dp)
call ce%broker%setcommission(commission=0.001_dp)
call ce%addsizer(fixed_size(stake=10.0_dp))
call ce%addstrategy(sma_cross())
call ce%addanalyzer(trade_analyzer(), 'trades')
call ce%addanalyzer(sharpe_ratio(timeframe=tf_days, annualize=.true.), 'sharpe')
call ce%addanalyzer(drawdown_an(), 'drawdown')
call ce%addanalyzer(returns_an(), 'returns')
call ce%run()
s => ce%strategy()
print '(/,a,f12.2)', 'final value: ', ce%broker%get_value()
a => s%get_analyzer('trades')
select type (a)
type is (trade_analyzer)
   print '(a,i0,a,i0,a,i0)', 'trades: ', a%total_closed, ', won ', nint(a%won%total), ', lost ', &
      nint(a%lost%total)
end select
a => s%get_analyzer('sharpe')
select type (a)
type is (sharpe_ratio)
   print '(a,f8.4)', 'annualized Sharpe ratio (daily): ', a%sharperatio
end select
a => s%get_analyzer('drawdown')
select type (a)
type is (drawdown_an)
   print '(a,f8.2,a,i0,a)', 'maximum drawdown: ', a%max_drawdown, '% over ', nint(a%max_len), ' bars'
end select
a => s%get_analyzer('returns')
select type (a)
type is (returns_an)
   print '(a,f8.2,a)', 'annualized return: ', a%rnorm100, '%'
end select
end program xsmacross
