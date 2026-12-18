!> The simulated broker of fbacktrader (backtrader's BackBroker) with its orders,
!> commission schemes, positions and trades (order.py, comminfo.py, position.py,
!> trade.py, fillers.py and brokers/bbroker.py). Orders are kept in a pool indexed by
!> their reference (order.ref), which strategies use where backtrader uses objects.
module bt_broker
use bt_base
use bt_feed
implicit none
private
public :: exbit_t, order_data, order_t, comminfo_t, position_t, trade_t, trade_history_t, &
   broker_t, make_comminfo, order_status_name, order_exec_name, &
   o_market, o_close, o_limit, o_stop, o_stoplimit, o_stoptrail, o_stoptraillimit, o_historical, &
   s_created, s_submitted, s_accepted, s_partial, s_completed, s_canceled, s_expired, s_margin, &
   s_rejected, o_buy, o_sell, comm_perc, comm_fixed, filler_none, filler_fixedsize, &
   filler_fixedbarperc, filler_barpointperc, trade_created, trade_open, trade_closed

! execution types, order types and statuses (Order.ExecTypes, OrdTypes, Status)
integer, parameter :: o_market = 0, o_close = 1, o_limit = 2, o_stop = 3, o_stoplimit = 4, &
   o_stoptrail = 5, o_stoptraillimit = 6, o_historical = 7
integer, parameter :: o_buy = 0, o_sell = 1
integer, parameter :: s_created = 0, s_submitted = 1, s_accepted = 2, s_partial = 3, &
   s_completed = 4, s_canceled = 5, s_expired = 6, s_margin = 7, s_rejected = 8
integer, parameter :: comm_perc = 0, comm_fixed = 1
integer, parameter :: filler_none = 0, filler_fixedsize = 1, filler_fixedbarperc = 2, &
   filler_barpointperc = 3
integer, parameter :: trade_created = 0, trade_open = 1, trade_closed = 2

!> a part of an order's execution (OrderExecutionBit)
type :: exbit_t
   real(kind=dp) :: dt = 0, size = 0, price = 0, closed = 0, closedvalue = 0, closedcomm = 0, &
      opened = 0, openedvalue = 0, openedcomm = 0, value = 0, comm = 0, pnl = 0, psize = 0, &
      pprice = 0
end type exbit_t

!> the creation or execution data of an order (OrderData); margin is NaN for None
type :: order_data
   real(kind=dp) :: pclose = 0, dt = 0, size = 0, remsize = 0, price = 0, pricelimit = 0, &
      trailamount = 0, trailpercent = 0, plimit = 0, value = 0, comm = 0, margin = 0, pnl = 0, &
      psize = 0, pprice = 0
   type(exbit_t), allocatable :: exbits(:)
   integer :: nbits = 0, p1 = 0, p2 = 0      !< bits p1+1 to p2 are pending notification
end type order_data

!> an order (Order); prices of NaN, and trail amounts and validity of 0, mean None
type :: order_t
   integer :: ref = 0, data = 1, owner = 1, ordtype = o_buy, status = s_created
   integer :: exectype = o_market, tradeid = 0, oco = 0, parent = 0, plen = 0
   real(kind=dp) :: size = 0, price = 0, pricelimit = 0, valid = 0, trailamount = 0, &
      trailpercent = 0, dteos = 0, pannotated = 0, limitoffset = 0
   logical :: has_price = .false., has_pricelimit = .false., has_pannotated = .false.
   logical :: transmit = .true., simulated = .false., histnotify = .false., triggered = .false.
   logical :: active = .true., info_coc = .true.
   type(order_data) :: created, executed
   integer :: comminfo = 0
contains
   procedure :: isbuy => order_isbuy
   procedure :: issell => order_issell
   procedure :: alive => order_alive
end type order_t

!> a commission scheme (CommInfoBase); margin NaN for None; automargin 0 for False
type :: comminfo_t
   real(kind=dp) :: commission = 0, mult = 1, margin = 0, interest = 0, leverage = 1, &
      automargin = 0, creditrate = 0
   integer :: commtype = comm_perc
   logical :: stocklike = .true., percabs = .false., interest_long = .false.
contains
   procedure :: get_margin => ci_get_margin
   procedure :: getsize => ci_getsize
   procedure :: getoperationcost => ci_getoperationcost
   procedure :: getvaluesize => ci_getvaluesize
   procedure :: getvalue => ci_getvalue
   procedure :: getcommission => ci_getcommission
   procedure :: profitandloss => ci_profitandloss
   procedure :: cashadjust => ci_cashadjust
   procedure :: get_credit_interest => ci_get_credit_interest
end type comminfo_t

!> a position in an asset (Position); adjbase NaN for None, datetime that of its
!> last update
type :: position_t
   real(kind=dp) :: size = 0, price = 0, price_orig = 0, adjbase = 0, upopened = 0, &
      upclosed = 0, datetime = 0
   logical :: has_adjbase = .false.
contains
   procedure :: update => position_update
   procedure :: pseudoupdate => position_pseudoupdate
end type position_t

!> a state of a trade (TradeHistory)
type :: trade_history_t
   integer :: status = 0, barlen = 0
   real(kind=dp) :: dt = 0, size = 0, price = 0, value = 0, pnl = 0, pnlcomm = 0
   integer :: order = 0
   real(kind=dp) :: ev_size = 0, ev_price = 0, ev_commission = 0
end type trade_history_t

!> a trade: a position opened and closed in an asset (Trade)
type :: trade_t
   integer :: ref = 0, data = 1, tradeid = 0, status = trade_created
   real(kind=dp) :: size = 0, price = 0, value = 0, commission = 0, pnl = 0, pnlcomm = 0
   real(kind=dp) :: peak_size = 0                 !< the largest size held (signed)
   logical :: justopened = .false., isopen = .false., isclosed = .false., long = .false.
   integer :: baropen = 0, barclose = 0, barlen = 0
   real(kind=dp) :: dtopen = 0, dtclose = 0
   logical :: historyon = .false.
   type(trade_history_t), allocatable :: history(:)
end type trade_t

type :: int_list
   integer, allocatable :: v(:)
   logical :: exists = .false.
end type int_list

!> the simulated broker (BackBroker)
type :: broker_t
   type(data_feed), pointer :: datas(:) => null()
   ! parameters
   real(kind=dp) :: p_cash = 10000, slip_perc = 0, slip_fixed = 0, fundstartval = 100
   logical :: checksubmit = .true., eosbar = .false., slip_open = .false., slip_match = .true., &
      slip_limit = .true., slip_out = .false., coc = .false., coo = .false., int2pnl = .true., &
      shortcash = .true., fundmode = .false.
   integer :: filler = filler_none
   real(kind=dp) :: filler_size = 0, filler_perc = 100, filler_minmov = 0
   ! state
   real(kind=dp) :: cash = 0, startingcash = 0, value = 0, valuemkt = 0, valuelever = 0, &
      valuemktlever = 0, leverage = 1, unrealized = 0, fundval = 100, fundshares = 0
   real(kind=dp), allocatable :: cash_addition(:)
   type(order_t), allocatable :: orders(:)        !< all orders, by ref
   integer :: n_orders = 0
   integer, allocatable :: pending(:), submitted(:), toactivate(:), pos_order(:)
   type(order_t), allocatable :: notifs(:)
   type(position_t), allocatable :: positions(:)
   real(kind=dp), allocatable :: d_credit(:)
   logical, allocatable :: has_credit(:)
   type(int_list), allocatable :: pchildren(:), ocol(:)
   integer, allocatable :: ocos(:)
   character(len=64), allocatable :: comm_names(:)
   type(comminfo_t), allocatable :: comminfos(:)   !< (0) is the default
   real(kind=dp) :: dtmaster = 0
contains
   procedure :: init => broker_init
   procedure :: setcommission => broker_setcommission
   procedure :: addcommissioninfo => broker_addcommissioninfo
   procedure :: getcommissioninfo => broker_getcommissioninfo
   procedure :: set_cash => broker_set_cash
   procedure :: add_cash => broker_add_cash
   procedure :: set_slippage_perc => broker_set_slippage_perc
   procedure :: set_slippage_fixed => broker_set_slippage_fixed
   procedure :: set_filler => broker_set_filler
   procedure :: pos => broker_pos
   procedure :: getposition => broker_getposition
   procedure :: get_value => broker_get_value
   procedure :: get_value_datas => broker_get_value_datas
   procedure :: get_notification => broker_get_notification
   procedure :: cancel => broker_cancel
   procedure :: buy => broker_buy
   procedure :: sell => broker_sell
   procedure :: next => broker_next
   procedure :: new_order => broker_new_order
   procedure :: submit => broker_submit
   procedure :: transmit_ => broker_transmit
   procedure :: check_submitted => broker_check_submitted
   procedure :: submit_accept => broker_submit_accept
   procedure :: bracketize => broker_bracketize
   procedure :: ococheck => broker_ococheck
   procedure :: ocoize => broker_ocoize
   procedure :: take_children => broker_take_children
   procedure :: notify => broker_notify
   procedure :: execute => broker_execute
   procedure :: try_exec => broker_try_exec
   procedure :: slip_up => broker_slip_up
   procedure :: slip_down => broker_slip_down
   procedure :: orders_open => broker_orders_open
   procedure :: position_value => broker_position_value
end type broker_t

contains

! ---------------------------------------------------------------- names

function order_status_name(s) result(n)
integer, intent(in) :: s
character(len=:), allocatable :: n
character(len=9), parameter :: names(0:8) = [character(len=9) :: 'Created', 'Submitted', &
   'Accepted', 'Partial', 'Completed', 'Canceled', 'Expired', 'Margin', 'Rejected']
n = trim(names(s))
end function order_status_name

function order_exec_name(e) result(n)
integer, intent(in) :: e
character(len=:), allocatable :: n
character(len=14), parameter :: names(0:7) = [character(len=14) :: 'Market', 'Close', 'Limit', &
   'Stop', 'StopLimit', 'StopTrail', 'StopTrailLimit', 'Historical']
n = trim(names(e))
end function order_exec_name

! ---------------------------------------------------------------- lists

subroutine push(list, x)
integer, allocatable, intent(inout) :: list(:)
integer, intent(in) :: x
if (.not. allocated(list)) allocate (list(0))
list = [list, x]
end subroutine push

!> remove the first x; false if absent
logical function remove(list, x) result(found)
integer, allocatable, intent(inout) :: list(:)
integer, intent(in) :: x
integer :: k
found = .false.
if (.not. allocated(list)) return
k = findloc(list, x, dim=1)
if (k == 0) return
list = [list(1:k - 1), list(k + 1:)]
found = .true.
end function remove

integer function popleft(list) result(x)
integer, allocatable, intent(inout) :: list(:)
x = list(1)
list = list(2:)
end function popleft

! ---------------------------------------------------------------- order

logical function order_isbuy(self)
class(order_t), intent(in) :: self
order_isbuy = self%ordtype == o_buy
end function order_isbuy

logical function order_issell(self)
class(order_t), intent(in) :: self
order_issell = self%ordtype == o_sell
end function order_issell

logical function order_alive(self)
class(order_t), intent(in) :: self
order_alive = any(self%status == [s_created, s_submitted, s_partial, s_accepted])
end function order_alive

!> an execution of an order (OrderData.add / addbit)
subroutine od_add(od, b)
type(order_data), intent(inout) :: od
type(exbit_t), intent(in) :: b
type(exbit_t), allocatable :: tmp(:)
real(kind=dp) :: oldvalue, newvalue
if (.not. allocated(od%exbits)) allocate (od%exbits(4))
if (od%nbits == size(od%exbits)) then
   allocate (tmp(2*size(od%exbits)))
   tmp(1:od%nbits) = od%exbits(1:od%nbits)
   call move_alloc(tmp, od%exbits)
end if
od%nbits = od%nbits + 1
od%exbits(od%nbits) = b
od%remsize = od%remsize - b%size
od%dt = b%dt
oldvalue = od%size*od%price
newvalue = b%size*b%price
od%size = od%size + b%size
od%price = (oldvalue + newvalue)/od%size
od%value = od%value + b%value
od%comm = od%comm + b%comm
od%pnl = od%pnl + b%pnl
od%psize = b%psize
od%pprice = b%pprice
end subroutine od_add

!> adjust a trailing stop to price (Order.trailadjust)
subroutine order_trailadjust(o, price_in)
type(order_t), intent(inout) :: o
real(kind=dp), intent(in) :: price_in
real(kind=dp) :: pamount, price
price = price_in
if (o%trailamount /= 0) then
   pamount = o%trailamount
else if (o%trailpercent /= 0) then
   pamount = price*o%trailpercent
else
   pamount = 0
end if
if (o%isbuy()) then
   price = price + pamount
   if (price < o%created%price) then
      o%created%price = price
      if (o%exectype == o_stoptraillimit) o%created%pricelimit = price - o%limitoffset
   end if
else
   price = price - pamount
   if (price > o%created%price) then
      o%created%price = price
      if (o%exectype == o_stoptraillimit) o%created%pricelimit = price - o%limitoffset
   end if
end if
end subroutine order_trailadjust

! ---------------------------------------------------------------- commissions

!> a commission scheme (CommInfoBase / setcommission): commission (a fraction if
!> percabs, else a percentage, for percentage schemes; per contract for fixed
!> ones), margin (NaN for None: a stock), mult, interest and leverage
function make_comminfo(commission, margin, mult, commtype, percabs, stocklike, interest, &
   interest_long, leverage, automargin) result(c)
real(kind=dp), intent(in), optional :: commission, margin, mult, interest, leverage, automargin
integer, intent(in), optional :: commtype
logical, intent(in), optional :: percabs, stocklike, interest_long
type(comminfo_t) :: c
logical :: has_commtype, has_margin
if (present(commission)) c%commission = commission
c%margin = nan()
if (present(margin)) c%margin = margin
if (present(mult)) c%mult = mult
if (present(percabs)) c%percabs = percabs
if (present(stocklike)) c%stocklike = stocklike
if (present(interest)) c%interest = interest
if (present(interest_long)) c%interest_long = interest_long
if (present(leverage)) c%leverage = leverage
if (present(automargin)) c%automargin = automargin
has_commtype = present(commtype)
if (has_commtype) c%commtype = commtype
has_margin = .false.
if (.not. is_nan(c%margin)) has_margin = c%margin /= 0
if (.not. has_commtype) then
   if (has_margin) then
      c%stocklike = .false.
      c%commtype = comm_fixed
   else
      c%stocklike = .true.
      c%commtype = comm_perc
   end if
end if
if (.not. c%stocklike .and. .not. has_margin) c%margin = 1.0_dp
if (c%commtype == comm_perc .and. .not. c%percabs) c%commission = c%commission/100.0_dp
c%creditrate = c%interest/365.0_dp
end function make_comminfo

real(kind=dp) function ci_get_margin(self, price)
class(comminfo_t), intent(in) :: self
real(kind=dp), intent(in) :: price
if (self%automargin == 0) then
   ci_get_margin = self%margin
else if (self%automargin < 0) then
   ci_get_margin = price*self%mult
else
   ci_get_margin = price*self%automargin
end if
end function ci_get_margin

!> the size that cash buys at price (int)
real(kind=dp) function ci_getsize(self, price, cash)
class(comminfo_t), intent(in) :: self
real(kind=dp), intent(in) :: price, cash
if (.not. self%stocklike) then
   ci_getsize = aint(self%leverage*floor(cash/self%get_margin(price)))
else
   ci_getsize = aint(self%leverage*floor(cash/price))
end if
end function ci_getsize

real(kind=dp) function ci_getoperationcost(self, size, price)
class(comminfo_t), intent(in) :: self
real(kind=dp), intent(in) :: size, price
if (.not. self%stocklike) then
   ci_getoperationcost = abs(size)*self%get_margin(price)
else
   ci_getoperationcost = abs(size)*price
end if
end function ci_getoperationcost

real(kind=dp) function ci_getvaluesize(self, size, price)
class(comminfo_t), intent(in) :: self
real(kind=dp), intent(in) :: size, price
if (.not. self%stocklike) then
   ci_getvaluesize = abs(size)*self%get_margin(price)
else
   ci_getvaluesize = size*price
end if
end function ci_getvaluesize

real(kind=dp) function ci_getvalue(self, position, price) result(value)
class(comminfo_t), intent(in) :: self
type(position_t), intent(in) :: position
real(kind=dp), intent(in) :: price
if (.not. self%stocklike) then
   value = abs(position%size)*self%get_margin(price)
   return
end if
if (position%size >= 0) then
   value = position%size*price
   return
end if
value = position%price*position%size
value = value + (position%price - price)*position%size
end function ci_getvalue

real(kind=dp) function ci_getcommission(self, size, price)
class(comminfo_t), intent(in) :: self
real(kind=dp), intent(in) :: size, price
if (self%commtype == comm_perc) then
   ci_getcommission = abs(size)*self%commission*price
else
   ci_getcommission = abs(size)*self%commission
end if
end function ci_getcommission

real(kind=dp) function ci_profitandloss(self, size, price, newprice)
class(comminfo_t), intent(in) :: self
real(kind=dp), intent(in) :: size, price, newprice
ci_profitandloss = size*(newprice - price)*self%mult
end function ci_profitandloss

real(kind=dp) function ci_cashadjust(self, size, price, newprice)
class(comminfo_t), intent(in) :: self
real(kind=dp), intent(in) :: size, price, newprice
if (.not. self%stocklike) then
   ci_cashadjust = size*(newprice - price)*self%mult
else
   ci_cashadjust = 0
end if
end function ci_cashadjust

!> the interest on a position from its last update to dt (days of the dates)
real(kind=dp) function ci_get_credit_interest(self, pos, dt) result(c)
class(comminfo_t), intent(in) :: self
type(position_t), intent(in) :: pos
real(kind=dp), intent(in) :: dt
integer :: d0, d1
c = 0
if (pos%size > 0 .and. .not. self%interest_long) return
d0 = dt_date(dt)
d1 = dt_date(pos%datetime)
if (d0 <= d1) return
c = (d0 - d1)*self%creditrate*abs(pos%size)*pos%price
end function ci_get_credit_interest

! ---------------------------------------------------------------- position

!> update with an execution of size at price (Position.update): the new size and
!> price, and the sizes opened and closed
subroutine position_update(self, size, price, dt, opened, closed)
class(position_t), intent(inout) :: self
real(kind=dp), intent(in) :: size, price
real(kind=dp), intent(in), optional :: dt
real(kind=dp), intent(out), optional :: opened, closed
real(kind=dp) :: oldsize, op, cl
if (present(dt)) self%datetime = dt
self%price_orig = self%price
oldsize = self%size
self%size = self%size + size
if (self%size == 0) then
   op = 0; cl = size
   self%price = 0
else if (oldsize == 0) then
   op = size; cl = 0
   self%price = price
else if (oldsize > 0) then
   if (size > 0) then
      op = size; cl = 0
      self%price = (self%price*oldsize + size*price)/self%size
   else if (self%size > 0) then
      op = 0; cl = size
   else
      op = self%size; cl = -oldsize
      self%price = price
   end if
else
   if (size < 0) then
      op = size; cl = 0
      self%price = (self%price*oldsize + size*price)/self%size
   else if (self%size < 0) then
      op = 0; cl = size
   else
      op = self%size; cl = -oldsize
      self%price = price
   end if
end if
self%upopened = op
self%upclosed = cl
if (present(opened)) opened = op
if (present(closed)) closed = cl
end subroutine position_update

!> the update on a copy (Position(size, price).update(...))
subroutine position_pseudoupdate(self, size, price, psize, pprice, opened, closed)
class(position_t), intent(in) :: self
real(kind=dp), intent(in) :: size, price
real(kind=dp), intent(out) :: psize, pprice, opened, closed
type(position_t) :: p
p%size = self%size
if (self%size /= 0) then
   p%price = self%price
else
   p%price = 0
end if
call p%update(size, price, opened=opened, closed=closed)
psize = p%size
pprice = p%price
end subroutine position_pseudoupdate

! ---------------------------------------------------------------- broker

subroutine broker_init(self, datas)
class(broker_t), intent(inout) :: self
type(data_feed), intent(in), target :: datas(:)
integer :: n
self%datas => datas
n = size(datas)
self%startingcash = self%p_cash
self%cash = self%p_cash
self%value = self%cash
self%valuemkt = 0; self%valuelever = 0; self%valuemktlever = 0; self%leverage = 1
self%unrealized = 0
if (allocated(self%orders)) deallocate (self%orders)
allocate (self%orders(64))
self%n_orders = 0
self%pending = [integer ::]
self%submitted = [integer ::]
self%toactivate = [integer ::]
self%pos_order = [integer ::]
if (allocated(self%notifs)) deallocate (self%notifs)
allocate (self%notifs(0))
if (allocated(self%positions)) deallocate (self%positions)
if (allocated(self%d_credit)) deallocate (self%d_credit)
if (allocated(self%has_credit)) deallocate (self%has_credit)
allocate (self%positions(n), self%d_credit(n), self%has_credit(n))
self%d_credit = 0
self%has_credit = .false.
if (allocated(self%pchildren)) deallocate (self%pchildren)
if (allocated(self%ocol)) deallocate (self%ocol)
if (allocated(self%ocos)) deallocate (self%ocos)
allocate (self%pchildren(64), self%ocol(64), self%ocos(64))
self%ocos = 0
self%fundval = self%fundstartval
self%fundshares = self%p_cash/self%fundval
self%cash_addition = [real(kind=dp) ::]
if (.not. allocated(self%comminfos)) then
   allocate (self%comminfos(0:0), self%comm_names(0:0))
   self%comminfos(0) = make_comminfo(percabs=.true.)
   self%comm_names(0) = ''
end if
end subroutine broker_init

!> set a commission scheme for the data named name (all data by default), as
!> backtrader's setcommission (percabs .true. by default: commission a fraction)
subroutine broker_setcommission(self, commission, margin, mult, commtype, percabs, stocklike, &
   interest, interest_long, leverage, automargin, name)
class(broker_t), intent(inout) :: self
real(kind=dp), intent(in), optional :: commission, margin, mult, interest, leverage, automargin
integer, intent(in), optional :: commtype
logical, intent(in), optional :: percabs, stocklike, interest_long
character(len=*), intent(in), optional :: name
logical :: pa, sl
pa = .true.
if (present(percabs)) pa = percabs
sl = .false.
if (present(stocklike)) sl = stocklike
call self%addcommissioninfo(make_comminfo(commission, margin, mult, commtype, pa, sl, interest, &
   interest_long, leverage, automargin), name)
end subroutine broker_setcommission

subroutine broker_addcommissioninfo(self, c, name)
class(broker_t), intent(inout) :: self
type(comminfo_t), intent(in) :: c
character(len=*), intent(in), optional :: name
type(comminfo_t), allocatable :: tmp(:)
character(len=64), allocatable :: tn(:)
integer :: k, n
if (.not. allocated(self%comminfos)) then
   allocate (self%comminfos(0:0), self%comm_names(0:0))
   self%comminfos(0) = make_comminfo(percabs=.true.)
   self%comm_names(0) = ''
end if
if (.not. present(name)) then
   self%comminfos(0) = c
   return
end if
do k = 1, ubound(self%comminfos, 1)
   if (self%comm_names(k) == name) then
      self%comminfos(k) = c
      return
   end if
end do
n = ubound(self%comminfos, 1)
allocate (tmp(0:n + 1), tn(0:n + 1))
tmp(0:n) = self%comminfos
tn(0:n) = self%comm_names
tmp(n + 1) = c
tn(n + 1) = name
call move_alloc(tmp, self%comminfos)
call move_alloc(tn, self%comm_names)
end subroutine broker_addcommissioninfo

!> the index of the commission scheme of data d
integer function broker_getcommissioninfo(self, d) result(k)
class(broker_t), intent(in) :: self
integer, intent(in) :: d
do k = 1, ubound(self%comminfos, 1)
   if (self%comm_names(k) == self%datas(d)%name) return
end do
k = 0
end function broker_getcommissioninfo

subroutine broker_set_cash(self, cash)
class(broker_t), intent(inout) :: self
real(kind=dp), intent(in) :: cash
self%startingcash = cash
self%cash = cash
self%p_cash = cash
self%value = cash
end subroutine broker_set_cash

!> add cash (or withdraw, if negative) at the next bar
subroutine broker_add_cash(self, cash)
class(broker_t), intent(inout) :: self
real(kind=dp), intent(in) :: cash
self%cash_addition = [self%cash_addition, cash]
end subroutine broker_add_cash

subroutine broker_set_slippage_perc(self, perc, slip_open, slip_limit, slip_match, slip_out)
class(broker_t), intent(inout) :: self
real(kind=dp), intent(in) :: perc
logical, intent(in), optional :: slip_open, slip_limit, slip_match, slip_out
self%slip_perc = perc
self%slip_fixed = 0
self%slip_open = .true.; self%slip_limit = .true.; self%slip_match = .true.; self%slip_out = .false.
if (present(slip_open)) self%slip_open = slip_open
if (present(slip_limit)) self%slip_limit = slip_limit
if (present(slip_match)) self%slip_match = slip_match
if (present(slip_out)) self%slip_out = slip_out
end subroutine broker_set_slippage_perc

subroutine broker_set_slippage_fixed(self, fixed, slip_open, slip_limit, slip_match, slip_out)
class(broker_t), intent(inout) :: self
real(kind=dp), intent(in) :: fixed
logical, intent(in), optional :: slip_open, slip_limit, slip_match, slip_out
self%slip_perc = 0
self%slip_fixed = fixed
self%slip_open = .true.; self%slip_limit = .true.; self%slip_match = .true.; self%slip_out = .false.
if (present(slip_open)) self%slip_open = slip_open
if (present(slip_limit)) self%slip_limit = slip_limit
if (present(slip_match)) self%slip_match = slip_match
if (present(slip_out)) self%slip_out = slip_out
end subroutine broker_set_slippage_fixed

!> fill orders partly by volume: filler_fixedsize (size, 0 for no limit),
!> filler_fixedbarperc (perc of the bar's volume), filler_barpointperc (minmov, perc)
subroutine broker_set_filler(self, kind, size, perc, minmov)
class(broker_t), intent(inout) :: self
integer, intent(in) :: kind
real(kind=dp), intent(in), optional :: size, perc, minmov
self%filler = kind
self%filler_size = 0; self%filler_perc = 100; self%filler_minmov = 0
if (present(size)) self%filler_size = size
if (present(perc)) self%filler_perc = perc
if (present(minmov)) self%filler_minmov = minmov
end subroutine broker_set_filler

!> mark the position of data d as used (the order of a Python defaultdict)
subroutine broker_pos(self, d)
class(broker_t), intent(inout) :: self
integer, intent(in) :: d
if (findloc(self%pos_order, d, dim=1) == 0) self%pos_order = [self%pos_order, d]
end subroutine broker_pos

type(position_t) function broker_getposition(self, d) result(p)
class(broker_t), intent(inout) :: self
integer, intent(in) :: d
call self%pos(d)
p = self%positions(d)
end function broker_getposition

!> the notifications, oldest first: false when there is none
logical function broker_get_notification(self, o) result(got)
class(broker_t), intent(inout) :: self
type(order_t), intent(out) :: o
got = size(self%notifs) > 0
if (.not. got) return
o = self%notifs(1)
self%notifs = self%notifs(2:)
end function broker_get_notification

!> the value of the portfolio (cash plus positions) as last computed, or of the
!> positions alone (mkt), or levered
real(kind=dp) function broker_get_value(self, mkt, lever) result(v)
class(broker_t), intent(in) :: self
logical, intent(in), optional :: mkt, lever
logical :: m, l
m = .false.; l = .false.
if (present(mkt)) m = mkt
if (present(lever)) l = lever
if (m) then
   v = merge(self%valuemktlever, self%valuemkt, l)
else
   v = merge(self%valuelever, self%value, l)
end if
end function broker_get_value

!> the value (get_value / _get_value): of the positions in datas, or of all,
!> recomputing the portfolio's value when datas is absent
real(kind=dp) function broker_get_value_datas(self, datas, lever) result(ret)
class(broker_t), intent(inout) :: self
integer, intent(in), optional :: datas(:)
logical, intent(in), optional :: lever
real(kind=dp) :: pos_value, pos_value_unlever, unrealized, dvalue, dunrealized, c, price
integer :: k, d, ci
integer, allocatable :: list(:)
logical :: lv
lv = .false.
if (present(lever)) lv = lever
pos_value = 0; pos_value_unlever = 0; unrealized = 0
do while (size(self%cash_addition) > 0)
   c = self%cash_addition(1)
   self%cash_addition = self%cash_addition(2:)
   self%fundshares = self%fundshares + c/self%fundval
   self%cash = self%cash + c
end do
if (present(datas)) then
   list = datas
else
   list = self%pos_order
end if
do k = 1, size(list)
   d = list(k)
   call self%pos(d)
   ci = self%getcommissioninfo(d)
   price = self%datas(d)%close()
   associate (cm => self%comminfos(ci), position => self%positions(d))
      if (.not. self%shortcash) then
         dvalue = cm%getvalue(position, price)
      else
         dvalue = cm%getvaluesize(position%size, price)
      end if
      dunrealized = cm%profitandloss(position%size, position%price, price)
      if (present(datas)) then
         if (size(datas) == 1) then
            if (lv .and. dvalue > 0) then
               dvalue = dvalue - dunrealized
               ret = (dvalue/cm%leverage) + dunrealized
               return
            end if
            ret = dvalue
            return
         end if
      end if
      if (.not. self%shortcash) dvalue = abs(dvalue)
      pos_value = pos_value + dvalue
      unrealized = unrealized + dunrealized
      if (dvalue > 0) then
         dvalue = dvalue - dunrealized
         pos_value_unlever = pos_value_unlever + (dvalue/cm%leverage)
         pos_value_unlever = pos_value_unlever + dunrealized
      else
         pos_value_unlever = pos_value_unlever + dvalue
      end if
   end associate
end do
self%value = self%cash + pos_value_unlever
self%fundval = self%value/self%fundshares
self%valuemkt = pos_value_unlever
self%valuelever = self%cash + pos_value
self%valuemktlever = pos_value
if (pos_value_unlever /= 0) then
   self%leverage = pos_value/pos_value_unlever
else
   self%leverage = pos_value/1.0_dp
end if
self%unrealized = unrealized
ret = merge(self%valuelever, self%value, lv)
end function broker_get_value_datas

!> the value of the position in data feed d at its current close, without the
!> side effects of get_value (as getvalue(datas=[d]) computes it)
real(kind=dp) function broker_position_value(self, d) result(v)
class(broker_t), intent(in) :: self
integer, intent(in) :: d
integer :: ci
ci = self%getcommissioninfo(d)
if (.not. self%shortcash) then
   v = self%comminfos(ci)%getvalue(self%positions(d), self%datas(d)%close())
else
   v = self%comminfos(ci)%getvaluesize(self%positions(d)%size, self%datas(d)%close())
end if
end function broker_position_value

!> the refs of the open orders (get_orders_open)
function broker_orders_open(self) result(refs)
class(broker_t), intent(in) :: self
integer, allocatable :: refs(:)
refs = pack(self%pending, self%pending > 0)
end function broker_orders_open

!> a new order (BuyOrder / SellOrder): its ref
integer function broker_new_order(self, ordtype, owner, d, osize, price, plimit, exectype, valid, &
   tradeid, trailamount, trailpercent, parent, transmit, histnotify, valid_day, valid_delta, &
   coc) result(ref)
class(broker_t), intent(inout) :: self
integer, intent(in) :: ordtype, owner, d
real(kind=dp), intent(in) :: osize
real(kind=dp), intent(in), optional :: price, plimit, valid, trailamount, trailpercent, &
   valid_delta
integer, intent(in), optional :: exectype, tradeid, parent
logical, intent(in), optional :: transmit, histnotify, valid_day, coc
type(order_t) :: o
type(order_t), allocatable :: tmp(:)
type(int_list), allocatable :: tl(:)
integer, allocatable :: ti(:)
real(kind=dp) :: pclose, oprice, dcreated, tprice
integer :: y, m, dd, hh, mm, ss, us
self%n_orders = self%n_orders + 1
ref = self%n_orders
if (ref > size(self%orders)) then
   allocate (tmp(2*size(self%orders)))
   tmp(1:ref - 1) = self%orders(1:ref - 1)
   call move_alloc(tmp, self%orders)
   allocate (tl(2*size(self%pchildren)))
   tl(1:size(self%pchildren)) = self%pchildren
   call move_alloc(tl, self%pchildren)
   allocate (tl(2*size(self%ocol)))
   tl(1:size(self%ocol)) = self%ocol
   call move_alloc(tl, self%ocol)
   allocate (ti(2*size(self%ocos)))
   ti = 0
   ti(1:size(self%ocos)) = self%ocos
   call move_alloc(ti, self%ocos)
end if
o%ref = ref
o%ordtype = ordtype
o%owner = owner
o%data = d
o%size = osize
o%exectype = o_market
if (present(exectype)) o%exectype = exectype
if (present(price)) then
   o%has_price = .not. is_nan(price)
   if (o%has_price) o%price = price
end if
if (present(plimit)) then
   o%has_pricelimit = .not. is_nan(plimit)
   if (o%has_pricelimit) o%pricelimit = plimit
end if
if (present(tradeid)) o%tradeid = tradeid
if (present(trailamount)) o%trailamount = trailamount
if (present(trailpercent)) o%trailpercent = trailpercent
if (present(parent)) o%parent = parent
if (present(transmit)) o%transmit = transmit
if (present(histnotify)) o%histnotify = histnotify
if (present(coc)) o%info_coc = coc
o%active = o%parent == 0
o%status = s_created
if (.not. o%isbuy()) o%size = -o%size
associate (data => self%datas(d))
   pclose = data%close()
   if ((.not. o%has_price .or. o%price == 0) .and. (.not. o%has_pricelimit .or. o%pricelimit == 0)) then
      oprice = pclose
   else
      oprice = merge(o%price, 0.0_dp, o%has_price)
   end if
   dcreated = data%datetime()
   ! created (OrderData)
   o%created%pclose = pclose
   o%created%dt = dcreated
   o%created%size = o%size
   o%created%remsize = 0
   o%created%price = oprice
   o%created%pricelimit = merge(o%pricelimit, 0.0_dp, o%has_pricelimit)
   o%created%trailamount = o%trailamount
   o%created%trailpercent = o%trailpercent
   if (o%created%pricelimit == 0) o%created%pricelimit = o%created%price
   if (o%has_pricelimit .and. o%pricelimit /= 0 .and. o%created%price == 0) &
      o%created%price = o%pricelimit
   o%created%margin = nan()
   if (o%exectype == o_stoptrail .or. o%exectype == o_stoptraillimit) then
      o%limitoffset = o%created%price - o%created%pricelimit
      tprice = o%created%price
      o%created%price = merge(pos_inf(), neg_inf(), o%isbuy())
      call order_trailadjust(o, tprice)
   else
      o%limitoffset = 0
   end if
   o%executed%remsize = o%size
   o%executed%margin = nan()
   o%executed%dt = nan()
   ! validity: an absolute date number, a delta in days, or the end of the day
   if (present(valid)) o%valid = valid
   if (present(valid_delta)) then
      if (valid_delta == 0) then
         call num2date(dcreated, y, m, dd, hh, mm, ss, us)
         o%valid = date2num(y, m, dd, 23, 59, 59, 9999)
      else
         o%valid = dcreated + valid_delta
      end if
   end if
   if (present(valid_day)) then
      if (valid_day) then
         call num2date(dcreated, y, m, dd, hh, mm, ss, us)
         o%valid = date2num(y, m, dd, 23, 59, 59, 9999)
      end if
   end if
   o%dteos = data%eos()
end associate
self%orders(ref) = o
end function broker_new_order

!> place a buy order (broker.buy): the ref of the order; oco the ref of an order
!> of the one-cancels-other group
integer function broker_buy(self, owner, d, size, price, plimit, exectype, valid, tradeid, oco, &
   trailamount, trailpercent, parent, transmit, histnotify, valid_day, valid_delta, coc, &
   checksubmit) result(ref)
class(broker_t), intent(inout) :: self
integer, intent(in) :: owner, d
real(kind=dp), intent(in) :: size
real(kind=dp), intent(in), optional :: price, plimit, valid, trailamount, trailpercent, &
   valid_delta
integer, intent(in), optional :: exectype, tradeid, oco, parent
logical, intent(in), optional :: transmit, histnotify, valid_day, coc, checksubmit
ref = self%new_order(o_buy, owner, d, size, price, plimit, exectype, valid, tradeid, trailamount, &
   trailpercent, parent, transmit, histnotify, valid_day, valid_delta, coc)
call self%ocoize(ref, oco)
call self%submit(ref, checksubmit)
end function broker_buy

integer function broker_sell(self, owner, d, size, price, plimit, exectype, valid, tradeid, oco, &
   trailamount, trailpercent, parent, transmit, histnotify, valid_day, valid_delta, coc, &
   checksubmit) result(ref)
class(broker_t), intent(inout) :: self
integer, intent(in) :: owner, d
real(kind=dp), intent(in) :: size
real(kind=dp), intent(in), optional :: price, plimit, valid, trailamount, trailpercent, &
   valid_delta
integer, intent(in), optional :: exectype, tradeid, oco, parent
logical, intent(in), optional :: transmit, histnotify, valid_day, coc, checksubmit
ref = self%new_order(o_sell, owner, d, size, price, plimit, exectype, valid, tradeid, trailamount, &
   trailpercent, parent, transmit, histnotify, valid_day, valid_delta, coc)
call self%ocoize(ref, oco)
call self%submit(ref, checksubmit)
end function broker_sell

!> the order's parent's ref (itself if none), or 0 if the parent is gone
integer function broker_take_children(self, ref) result(pref)
class(broker_t), intent(inout) :: self
integer, intent(in) :: ref
pref = self%orders(ref)%parent
if (pref == 0) pref = ref
if (ref /= pref) then
   if (.not. self%pchildren(pref)%exists) then
      call order_reject(self%orders(ref), self%datas)
      call self%notify(ref)
      pref = 0
   end if
end if
end function broker_take_children

subroutine order_reject(o, datas)
type(order_t), intent(inout) :: o
type(data_feed), intent(in) :: datas(:)
if (o%status == s_rejected) return
o%status = s_rejected
if (.not. o%simulated) o%executed%dt = datas(o%data)%datetime()
end subroutine order_reject

subroutine broker_submit(self, ref, check)
class(broker_t), intent(inout) :: self
integer, intent(in) :: ref
logical, intent(in), optional :: check
integer :: pref, k
pref = self%take_children(ref)
if (pref == 0) return
if (.not. self%pchildren(pref)%exists) then
   self%pchildren(pref)%exists = .true.
   self%pchildren(pref)%v = [integer ::]
end if
call push(self%pchildren(pref)%v, ref)
if (self%orders(ref)%transmit) then
   do k = 1, size(self%pchildren(pref)%v)
      call self%transmit_(self%pchildren(pref)%v(k), check)
   end do
end if
end subroutine broker_submit

subroutine broker_transmit(self, ref, check)
class(broker_t), intent(inout) :: self
integer, intent(in) :: ref
logical, intent(in), optional :: check
logical :: c
c = .true.
if (present(check)) c = check
if (c .and. self%checksubmit) then
   self%orders(ref)%status = s_submitted
   self%orders(ref)%plen = self%datas(self%orders(ref)%data)%len()
   call push(self%submitted, ref)
   call self%notify(ref)
else
   call self%submit_accept(ref)
end if
end subroutine broker_transmit

subroutine broker_submit_accept(self, ref)
class(broker_t), intent(inout) :: self
integer, intent(in) :: ref
self%orders(ref)%has_pannotated = .false.
self%orders(ref)%status = s_submitted
self%orders(ref)%plen = self%datas(self%orders(ref)%data)%len()
self%orders(ref)%status = s_accepted
call push(self%pending, ref)
call self%notify(ref)
end subroutine broker_submit_accept

!> check that the submitted orders can be paid for (check_submitted)
subroutine broker_check_submitted(self)
class(broker_t), intent(inout) :: self
real(kind=dp) :: cash
type(position_t), allocatable :: positions(:)
logical, allocatable :: have(:)
integer :: ref, d
cash = self%cash
allocate (positions(size(self%datas)), have(size(self%datas)))
have = .false.
do while (size(self%submitted) > 0)
   ref = popleft(self%submitted)
   if (self%take_children(ref) == 0) cycle
   d = self%orders(ref)%data
   if (.not. have(d)) then
      call self%pos(d)
      positions(d)%size = self%positions(d)%size
      positions(d)%price = merge(self%positions(d)%price, 0.0_dp, self%positions(d)%size /= 0)
      have(d) = .true.
   end if
   call self%execute(ref, cash=cash, position=positions(d))
   if (cash >= 0) then
      call self%submit_accept(ref)
      cycle
   end if
   self%orders(ref)%status = s_margin
   if (.not. self%orders(ref)%simulated) self%orders(ref)%executed%dt = &
      self%datas(d)%datetime()
   call self%notify(ref)
   call self%ococheck(ref)
   call self%bracketize(ref, cancel=.true.)
end do
end subroutine broker_check_submitted

!> on an execution or cancellation: cancel the other orders of a bracket, or
!> activate the children of an executed parent
subroutine broker_bracketize(self, ref, cancel)
class(broker_t), intent(inout) :: self
integer, intent(in) :: ref
logical, intent(in), optional :: cancel
integer :: pref, o
logical :: c, parent, ok
c = .false.
if (present(cancel)) c = cancel
pref = self%orders(ref)%parent
if (pref == 0) pref = ref
parent = ref == pref
if (.not. self%pchildren(pref)%exists) then
   self%pchildren(pref)%exists = .true.
   self%pchildren(pref)%v = [integer ::]
end if
if (c .or. .not. parent) then
   do while (size(self%pchildren(pref)%v) > 0)
      o = popleft(self%pchildren(pref)%v)
      ok = self%cancel(o, bracket=.true.)
   end do
   self%pchildren(pref)%exists = .false.
else
   o = popleft(self%pchildren(pref)%v)
   do o = 1, size(self%pchildren(pref)%v)
      call push(self%toactivate, self%pchildren(pref)%v(o))
   end do
end if
end subroutine broker_bracketize

!> cancel the other orders of the one-cancels-other group of an order
subroutine broker_ococheck(self, ref)
class(broker_t), intent(inout) :: self
integer, intent(in) :: ref
integer :: parentref, ocoref, i, o
integer, allocatable :: ocol(:)
parentref = self%ocos(ref)
ocoref = 0
if (parentref > 0) ocoref = self%ocos(parentref)
if (ocoref == 0) return
if (.not. self%ocol(ocoref)%exists) return
ocol = self%ocol(ocoref)%v
self%ocol(ocoref)%exists = .false.
if (size(ocol) == 0) return
do i = size(self%pending), 1, -1
   o = self%pending(i)
   if (o > 0) then
      if (any(ocol == o)) then
         self%pending = [self%pending(1:i - 1), self%pending(i + 1:)]
         self%orders(o)%status = s_canceled
         if (.not. self%orders(o)%simulated) self%orders(o)%executed%dt = &
            self%datas(self%orders(o)%data)%datetime()
         call self%notify(o)
      end if
   end if
end do
end subroutine broker_ococheck

subroutine broker_ocoize(self, ref, oco)
class(broker_t), intent(inout) :: self
integer, intent(in) :: ref
integer, intent(in), optional :: oco
integer :: leader
leader = ref
if (present(oco)) then
   if (oco > 0) leader = self%ocos(oco)
end if
self%ocos(ref) = leader
if (.not. self%ocol(leader)%exists) then
   self%ocol(leader)%exists = .true.
   self%ocol(leader)%v = [integer ::]
end if
call push(self%ocol(leader)%v, ref)
end subroutine broker_ocoize

!> cancel an order: false if it is not pending
logical function broker_cancel(self, ref, bracket) result(ok)
class(broker_t), intent(inout) :: self
integer, intent(in) :: ref
logical, intent(in), optional :: bracket
logical :: b
b = .false.
if (present(bracket)) b = bracket
ok = remove(self%pending, ref)
if (.not. ok) return
self%orders(ref)%status = s_canceled
if (.not. self%orders(ref)%simulated) self%orders(ref)%executed%dt = &
   self%datas(self%orders(ref)%data)%datetime()
call self%notify(ref)
call self%ococheck(ref)
if (.not. b) call self%bracketize(ref, cancel=.true.)
end function broker_cancel

!> queue a notification: a copy of the order, its new executions pending
subroutine broker_notify(self, ref)
class(broker_t), intent(inout) :: self
integer, intent(in) :: ref
associate (ex => self%orders(ref)%executed)
   ex%p1 = ex%p2
   ex%p2 = ex%nbits
end associate
self%notifs = [self%notifs, self%orders(ref)]
end subroutine broker_notify

!> execute an order (_execute): with ago and price, a real execution; without, a
!> check of the cash an order needs (on cash and position, returning the cash left)
subroutine broker_execute(self, ref, ago, price, cash, position, dtcoc)
class(broker_t), intent(inout) :: self
integer, intent(in) :: ref
integer, intent(in), optional :: ago
real(kind=dp), intent(in), optional :: price, dtcoc
real(kind=dp), intent(inout), optional :: cash
type(position_t), intent(inout), optional :: position
real(kind=dp) :: size, pr, pprice_orig, psize, pprice, opened, closed, pnl, c, closedvalue, &
   closecash, closedcomm, openedvalue, opencash, openedcomm, popened, adjsize, execsize, maxsize, &
   parts, alloc_vol, dtx
integer :: d, ci, a
type(exbit_t) :: b
logical :: real_exec
real_exec = present(ago)
if (real_exec) then
   if (.not. present(price)) return
   if (is_nan(price)) return
end if
associate (o => self%orders(ref))
   d = o%data
   if (self%filler == filler_none .or. .not. real_exec) then
      size = o%executed%remsize
   else
      a = self%datas(d)%len() + ago
      select case (self%filler)
      case (filler_fixedsize)
         maxsize = self%filler_size
         if (maxsize == 0) maxsize = real(huge(1), dp)
         size = min(self%datas(d)%v_volume(a), abs(o%executed%remsize), maxsize)
      case (filler_fixedbarperc)
         maxsize = floor(self%datas(d)%v_volume(a)*self%filler_perc/100)
         size = min(maxsize, abs(o%executed%remsize))
      case default
         parts = 1
         if (self%filler_minmov /= 0) parts = floor((self%datas(d)%v_high(a) - &
            self%datas(d)%v_low(a) + self%filler_minmov)/self%filler_minmov)
         alloc_vol = floor(((self%datas(d)%v_volume(a)/parts)*self%filler_perc)/100.0_dp)
         size = min(alloc_vol, abs(o%executed%remsize))
      end select
      if (.not. o%isbuy()) size = -size
   end if
end associate
ci = self%getcommissioninfo(d)
call self%pos(d)
associate (o => self%orders(ref), cm => self%comminfos(ci))
   if (real_exec) then
      pr = price
      pprice_orig = self%positions(d)%price
      call self%positions(d)%pseudoupdate(size, pr, psize, pprice, opened, closed)
      pnl = cm%profitandloss(-closed, pprice_orig, pr)
      c = self%cash
   else
      pnl = 0
      if (.not. self%coo) then
         pr = o%created%price
      else if (o%exectype == o_market) then
         pr = self%datas(d)%open()
      else
         pr = o%created%price
      end if
      pprice_orig = pr
      call position%update(size, pr, opened=opened, closed=closed)
      psize = position%size
      pprice = position%price
      c = cash
   end if
   if (closed /= 0) then
      if (self%shortcash) then
         closedvalue = cm%getvaluesize(-closed, pprice_orig)
      else
         closedvalue = cm%getoperationcost(closed, pprice_orig)
      end if
      closecash = closedvalue
      if (closedvalue > 0) closecash = closecash/cm%leverage
      c = c + closecash + pnl*merge(1.0_dp, 0.0_dp, cm%stocklike)
      closedcomm = cm%getcommission(closed, pr)
      c = c - closedcomm
      if (real_exec) then
         c = c + cm%cashadjust(-closed, self%positions(d)%adjbase, pr)
         self%cash = c
      end if
   else
      closedvalue = 0
      closedcomm = 0
   end if
   popened = opened
   if (opened /= 0) then
      if (self%shortcash) then
         openedvalue = cm%getvaluesize(opened, pr)
      else
         openedvalue = cm%getoperationcost(opened, pr)
      end if
      opencash = openedvalue
      if (openedvalue > 0) opencash = opencash/cm%leverage
      c = c - opencash
      openedcomm = cm%getcommission(opened, pr)
      c = c - openedcomm
      if (c < 0) then
         opened = 0
         openedvalue = 0
         openedcomm = 0
      else if (real_exec) then
         if (abs(psize) > abs(opened)) then
            adjsize = psize - opened
            c = c + cm%cashadjust(adjsize, self%positions(d)%adjbase, pr)
         end if
         self%positions(d)%adjbase = pr
         self%positions(d)%has_adjbase = .true.
         self%cash = c
      end if
   else
      openedvalue = 0
      openedcomm = 0
   end if
   if (.not. real_exec) then
      cash = c
      return
   end if
   execsize = closed + opened
   if (execsize /= 0) then
      call self%positions(d)%update(execsize, pr, self%datas(d)%datetime())
      if (closed /= 0 .and. self%int2pnl) then
         closedcomm = closedcomm + self%d_credit(d)
         self%d_credit(d) = 0
      end if
      if (present(dtcoc)) then
         dtx = dtcoc
      else
         dtx = self%datas(d)%datetime(ago)
      end if
      b%dt = dtx
      b%size = execsize
      b%price = pr
      b%closed = closed
      b%opened = opened
      b%closedvalue = closedvalue
      b%openedvalue = openedvalue
      b%closedcomm = closedcomm
      b%openedcomm = openedcomm
      b%value = closedvalue + openedvalue
      b%comm = closedcomm + openedcomm
      b%pnl = pnl
      b%psize = psize
      b%pprice = pprice
      call od_add(o%executed, b)
      o%executed%margin = cm%margin
      if (o%executed%remsize /= 0) then
         o%status = s_partial
      else
         o%status = s_completed
      end if
      o%comminfo = ci
      call self%notify(ref)
      call self%ococheck(ref)
   end if
   if (popened /= 0 .and. opened == 0) then
      o%status = s_margin
      if (.not. o%simulated) o%executed%dt = self%datas(d)%datetime()
      call self%notify(ref)
      call self%ococheck(ref)
      call self%bracketize(ref, cancel=.true.)
   end if
end associate
end subroutine broker_execute

!> the price after slippage upwards, NaN if none can be given (_slip_up)
real(kind=dp) function broker_slip_up(self, pmax, price, doslip, lim) result(p)
class(broker_t), intent(in) :: self
real(kind=dp), intent(in) :: pmax, price
logical, intent(in), optional :: doslip, lim
real(kind=dp) :: pslip
logical :: ds, li
ds = .true.; li = .false.
if (present(doslip)) ds = doslip
if (present(lim)) li = lim
p = price
if (.not. ds) return
if (self%slip_perc /= 0) then
   pslip = price*(1 + self%slip_perc)
else if (self%slip_fixed /= 0) then
   pslip = price + self%slip_fixed
else
   return
end if
if (pslip <= pmax) then
   p = pslip
else if (self%slip_match .or. (li .and. self%slip_limit)) then
   if (.not. self%slip_out) then
      p = pmax
   else
      p = pslip
   end if
else
   p = nan()
end if
end function broker_slip_up

real(kind=dp) function broker_slip_down(self, pmin, price, doslip, lim) result(p)
class(broker_t), intent(in) :: self
real(kind=dp), intent(in) :: pmin, price
logical, intent(in), optional :: doslip, lim
real(kind=dp) :: pslip
logical :: ds, li
ds = .true.; li = .false.
if (present(doslip)) ds = doslip
if (present(lim)) li = lim
p = price
if (.not. ds) return
if (self%slip_perc /= 0) then
   pslip = price*(1 - self%slip_perc)
else if (self%slip_fixed /= 0) then
   pslip = price - self%slip_fixed
else
   return
end if
if (pslip >= pmin) then
   p = pslip
else if (self%slip_match .or. (li .and. self%slip_limit)) then
   if (.not. self%slip_out) then
      p = pmin
   else
      p = pslip
   end if
else
   p = nan()
end if
end function broker_slip_down

!> try to execute an order on the current bar of its data (_try_exec)
subroutine broker_try_exec(self, ref)
class(broker_t), intent(inout) :: self
integer, intent(in) :: ref
real(kind=dp) :: popen, phigh, plow, pclose, pcreated, plimit
integer :: d
d = self%orders(ref)%data
if (self%datas(d)%has_tick) then
   popen = self%datas(d)%tick_open
   phigh = self%datas(d)%tick_high
   plow = self%datas(d)%tick_low
   pclose = self%datas(d)%tick_close
else
   popen = self%datas(d)%open()
   phigh = self%datas(d)%high()
   plow = self%datas(d)%low()
   pclose = self%datas(d)%close()
end if
pcreated = self%orders(ref)%created%price
plimit = self%orders(ref)%created%pricelimit
select case (self%orders(ref)%exectype)
case (o_market)
   call exec_market()
case (o_close)
   call exec_close()
case (o_limit)
   call exec_limit(pcreated)
case (o_stop, o_stoptrail)
   call exec_stop()
case (o_stoplimit, o_stoptraillimit)
   if (self%orders(ref)%triggered) then
      call exec_limit(plimit)
   else
      call exec_stoplimit()
   end if
case (o_historical)
   call self%execute(ref, ago=0, price=self%orders(ref)%created%price)
end select
contains
subroutine exec_market()
real(kind=dp) :: exprice, p
logical :: coc
coc = self%coc .and. self%orders(ref)%info_coc
if (coc) then
   exprice = self%orders(ref)%created%pclose
else
   if (.not. self%coo .and. self%datas(d)%datetime() <= self%orders(ref)%created%dt) return
   exprice = popen
end if
if (self%orders(ref)%isbuy()) then
   p = self%slip_up(phigh, exprice, doslip=self%slip_open)
else
   p = self%slip_down(plow, exprice, doslip=self%slip_open)
end if
if (coc) then
   call self%execute(ref, ago=0, price=p, dtcoc=self%orders(ref)%created%dt)
else
   call self%execute(ref, ago=0, price=p)
end if
end subroutine exec_market
subroutine exec_close()
real(kind=dp) :: dt0, execprice
integer :: ag
dt0 = self%datas(d)%datetime()
if (dt0 > self%orders(ref)%created%dt) then
   if (dt0 >= self%orders(ref)%dteos) then
      if (self%orders(ref)%has_pannotated .and. dt0 > self%orders(ref)%dteos) then
         ag = -1
         execprice = self%orders(ref)%pannotated
      else
         ag = 0
         execprice = pclose
      end if
      call self%execute(ref, ago=ag, price=execprice)
      return
   end if
end if
self%orders(ref)%pannotated = pclose
self%orders(ref)%has_pannotated = .true.
end subroutine exec_close
subroutine exec_limit(plim)
real(kind=dp), intent(in) :: plim
real(kind=dp) :: pmax, p
if (self%orders(ref)%isbuy()) then
   if (plim >= popen) then
      pmax = min(phigh, plim)
      p = self%slip_up(pmax, popen, doslip=self%slip_open, lim=.true.)
      call self%execute(ref, ago=0, price=p)
   else if (plim >= plow) then
      call self%execute(ref, ago=0, price=plim)
   end if
else
   if (plim <= popen) then
      ! backtrader passes plimit, not max(plow, plimit), as the bound
      p = self%slip_down(plim, popen, doslip=self%slip_open, lim=.true.)
      call self%execute(ref, ago=0, price=p)
   else if (plim <= phigh) then
      call self%execute(ref, ago=0, price=plim)
   end if
end if
end subroutine exec_limit
subroutine exec_stop()
real(kind=dp) :: p
if (self%orders(ref)%isbuy()) then
   if (popen >= pcreated) then
      p = self%slip_up(phigh, popen, doslip=self%slip_open)
      call self%execute(ref, ago=0, price=p)
   else if (phigh >= pcreated) then
      p = self%slip_up(phigh, pcreated)
      call self%execute(ref, ago=0, price=p)
   end if
else
   if (popen <= pcreated) then
      p = self%slip_down(plow, popen, doslip=self%slip_open)
      call self%execute(ref, ago=0, price=p)
   else if (plow <= pcreated) then
      p = self%slip_down(plow, pcreated)
      call self%execute(ref, ago=0, price=p)
   end if
end if
if (self%orders(ref)%alive() .and. self%orders(ref)%exectype == o_stoptrail) &
   call order_trailadjust(self%orders(ref), pclose)
end subroutine exec_stop
subroutine exec_stoplimit()
real(kind=dp) :: p
if (self%orders(ref)%isbuy()) then
   if (popen >= pcreated) then
      self%orders(ref)%triggered = .true.
      call exec_limit(plimit)
   else if (phigh >= pcreated) then
      self%orders(ref)%triggered = .true.
      if (popen > pclose) then
         if (plimit >= pcreated) then
            p = self%slip_up(phigh, pcreated, lim=.true.)
            call self%execute(ref, ago=0, price=p)
         else if (plimit >= pclose) then
            call self%execute(ref, ago=0, price=plimit)
         end if
      else
         if (plimit >= pcreated) then
            p = self%slip_up(phigh, pcreated, lim=.true.)
            call self%execute(ref, ago=0, price=p)
         end if
      end if
   end if
else
   if (popen <= pcreated) then
      self%orders(ref)%triggered = .true.
      call exec_limit(plimit)
   else if (plow <= pcreated) then
      self%orders(ref)%triggered = .true.
      if (popen <= pclose) then
         if (plimit <= pcreated) then
            p = self%slip_down(plow, pcreated, lim=.true.)
            call self%execute(ref, ago=0, price=p)
         else if (plimit <= pclose) then
            call self%execute(ref, ago=0, price=plimit)
         end if
      else
         if (plimit <= pcreated) then
            p = self%slip_down(plow, pcreated, lim=.true.)
            call self%execute(ref, ago=0, price=p)
         end if
      end if
   end if
end if
if (self%orders(ref)%alive() .and. self%orders(ref)%exectype == o_stoptraillimit) &
   call order_trailadjust(self%orders(ref), pclose)
end subroutine exec_stoplimit
end subroutine broker_try_exec

!> the broker's step on a new bar (next): accept submitted orders, charge
!> interest, execute pending orders, adjust futures cash and value the portfolio
subroutine broker_next(self)
class(broker_t), intent(inout) :: self
real(kind=dp) :: credit, dcredit, dt0, dummy
integer :: ref, k, d, ci
do while (size(self%toactivate) > 0)
   ref = popleft(self%toactivate)
   self%orders(ref)%active = .true.
end do
if (self%checksubmit) call self%check_submitted()
credit = 0
do k = 1, size(self%pos_order)
   d = self%pos_order(k)
   if (self%positions(d)%size /= 0) then
      ci = self%getcommissioninfo(d)
      dt0 = self%datas(d)%datetime()
      dcredit = self%comminfos(ci)%get_credit_interest(self%positions(d), dt0)
      self%d_credit(d) = self%d_credit(d) + dcredit
      credit = credit + dcredit
      self%positions(d)%datetime = dt0
   end if
end do
self%cash = self%cash - credit
call push(self%pending, 0)
do
   ref = popleft(self%pending)
   if (ref == 0) exit
   if (order_expire(self%orders(ref), self%datas)) then
      call self%notify(ref)
      call self%ococheck(ref)
      call self%bracketize(ref, cancel=.true.)
   else if (.not. self%orders(ref)%active) then
      call push(self%pending, ref)
   else
      call self%try_exec(ref)
      if (self%orders(ref)%alive()) then
         call push(self%pending, ref)
      else if (self%orders(ref)%status == s_completed) then
         call self%bracketize(ref)
      end if
   end if
end do
do k = 1, size(self%pos_order)
   d = self%pos_order(k)
   if (self%positions(d)%size /= 0) then
      ci = self%getcommissioninfo(d)
      self%cash = self%cash + self%comminfos(ci)%cashadjust(self%positions(d)%size, &
         self%positions(d)%adjbase, self%datas(d)%close())
      self%positions(d)%adjbase = self%datas(d)%close()
      self%positions(d)%has_adjbase = .true.
   end if
end do
dummy = self%get_value_datas()
end subroutine broker_next

!> expire an order whose validity has passed (Order.expire)
logical function order_expire(o, datas) result(expired)
type(order_t), intent(inout) :: o
type(data_feed), intent(in) :: datas(:)
expired = .false.
if (o%exectype == o_market) return
if (o%valid /= 0 .and. datas(o%data)%datetime() > o%valid) then
   o%status = s_expired
   o%executed%dt = datas(o%data)%datetime()
   expired = .true.
end if
end function order_expire

end module bt_broker
