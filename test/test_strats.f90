!> The strategies of tools/make_reference.py, for test_backtrader
module test_strats
use backtrader
implicit none
private
public :: base_rec, sma_cross, coo_strat, orders_strat, rebalance, big_orders

!> records the order and trade notifications as the reference does
type, abstract, extends(strategy_t) :: base_rec
   real(kind=dp), allocatable :: onotes(:), tnotes(:)
contains
   procedure :: notify_order => rec_order
   procedure :: notify_trade => rec_trade
end type base_rec

type, extends(base_rec) :: sma_cross
   integer :: fast = 10, slow = 30, cross = 0
contains
   procedure :: init => sma_init
   procedure :: next => sma_next
   procedure :: set_param => sma_set_param
end type sma_cross

type, extends(base_rec) :: coo_strat
   integer :: sma = 0
contains
   procedure :: init => coo_init
   procedure :: next_open => coo_next_open
   procedure :: next => noop_next
end type coo_strat

type, extends(base_rec) :: orders_strat
   integer :: o1 = 0
contains
   procedure :: next => orders_next
end type orders_strat

type, extends(base_rec) :: rebalance
contains
   procedure :: next => rebalance_next
end type rebalance

type, extends(base_rec) :: big_orders
contains
   procedure :: next => big_next
end type big_orders

contains

subroutine rec_order(self, order)
class(base_rec), intent(inout) :: self
type(order_t), intent(in) :: order
if (.not. allocated(self%onotes)) allocate (self%onotes(0))
associate (e => order%executed)
   self%onotes = [self%onotes, real(order%ref, dp), real(order%status, dp), e%size, e%price, &
      e%value, e%comm, e%pnl, e%dt]
end associate
end subroutine rec_order

subroutine rec_trade(self, trade)
class(base_rec), intent(inout) :: self
type(trade_t), intent(in) :: trade
if (.not. allocated(self%tnotes)) allocate (self%tnotes(0))
associate (t => trade)
   self%tnotes = [self%tnotes, real(t%ref, dp), real(t%status, dp), t%size, t%price, t%value, &
      t%commission, t%pnl, t%pnlcomm, real(t%barlen, dp), real(t%baropen, dp), &
      real(t%barclose, dp), t%dtopen, t%dtclose]
end associate
end subroutine rec_trade

subroutine noop_next(self)
class(coo_strat), intent(inout) :: self
if (.false.) print *, self%id
end subroutine noop_next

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

subroutine sma_set_param(self, name, value)
class(sma_cross), intent(inout) :: self
character(len=*), intent(in) :: name
real(kind=dp), intent(in) :: value
select case (name)
case ('fast'); self%fast = nint(value)
case ('slow'); self%slow = nint(value)
case default; call default_set_param(self, name, value)
end select
end subroutine sma_set_param

subroutine coo_init(self)
class(coo_strat), intent(inout) :: self
self%sma = self%add_indicator(bt_sma(data_line(self%datas(1), 'close'), 10))
end subroutine coo_init

subroutine coo_next_open(self)
class(coo_strat), intent(inout) :: self
if (self%position_size() == 0 .and. self%open() > self%ind(self%sma)) then
   call self%buy(size=2.0_dp)
else if (self%position_size() /= 0 .and. self%open() < self%ind(self%sma)) then
   call self%close_position()
end if
end subroutine coo_next_open

subroutine orders_next(self)
class(orders_strat), intent(inout) :: self
real(kind=dp) :: c
integer :: o1, r, refs(3)
c = self%close()
select case (self%len)
case (5)
   call self%buy(size=3.0_dp, exectype=o_limit, price=c*0.99_dp, valid=5.0_dp)
case (12)
   call self%buy(size=2.0_dp, exectype=o_stop, price=c*1.01_dp)
case (20)
   call self%sell(size=1.0_dp, exectype=o_stoplimit, price=c*0.99_dp, plimit=c*0.985_dp)
case (30)
   call self%sell(size=2.0_dp, exectype=o_stoptrail, trailamount=20.0_dp)
case (45)
   call self%buy(size=1.0_dp, exectype=o_stoptraillimit, trailpercent=0.01_dp, price=c, &
      plimit=c*1.002_dp)
case (60)
   call self%buy(size=4.0_dp, exectype=o_close)
case (70)
   call self%buy(size=1.0_dp, exectype=o_limit, price=c*0.95_dp, valid_day=.true.)
case (75)
   call self%buy(size=1.0_dp, exectype=o_limit, price=c*0.97_dp, order=self%o1)
case (78)
   call self%cancel(self%o1)
case (80)
   call self%buy(size=1.0_dp, exectype=o_limit, price=c*0.995_dp, order=o1)
   call self%sell(size=1.0_dp, exectype=o_stop, price=c*0.98_dp, oco=o1, order=r)
   call self%buy(size=1.0_dp, exectype=o_stop, price=c*1.005_dp, oco=o1, order=r)
case (100)
   call self%buy_bracket(refs, size=5.0_dp, price=c*0.995_dp, stopprice=c*0.97_dp, &
      limitprice=c*1.03_dp)
case (140)
   call self%sell_bracket(refs, size=5.0_dp, price=c*1.002_dp, stopprice=c*1.03_dp, &
      limitprice=c*0.97_dp)
case (180)
   call self%order_target_size(10.0_dp)
case (190)
   call self%order_target_value(20000.0_dp)
case (200)
   call self%order_target_percent(0.3_dp)
case (240)
   call self%order_target_size(0.0_dp)
end select
end subroutine orders_next

subroutine rebalance_next(self)
class(rebalance), intent(inout) :: self
integer :: i, n
if (mod(self%len, 21) == 1) then
   n = size(self%datas)
   do i = 0, n - 1
      call self%order_target_percent(merge(0.3_dp, 0.05_dp, i /= mod(self%len, n)), data=i + 1)
   end do
end if
end subroutine rebalance_next

subroutine big_next(self)
class(big_orders), intent(inout) :: self
if (self%len == 3 .or. self%len == 40) then
   call self%buy(size=4000000.0_dp)
else if (self%len == 120) then
   call self%close_position()
end if
end subroutine big_next

end module test_strats
