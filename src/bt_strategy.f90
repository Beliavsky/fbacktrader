!> Strategies, sizers and analyzers (backtrader's strategy.py, sizer.py, sizers and
!> analyzer.py). A strategy extends strategy_t: init declares indicators (lines from
!> bt_lines, or any array, with add_indicator), next trades, and the notify_* hooks
!> receive orders, trades, cash and value. Analyzers extend analyzer_t.
module bt_strategy
use bt_base
use bt_feed
use bt_lines
use bt_broker
implicit none
private
public :: strategy_t, indicator_ref, sizer_t, fixed_size, fixed_reverser, fixed_size_target, &
   percent_sizer, analyzer_t, timeframe_analyzer_t, analyzer_box, sizer_box, param_t, param, &
   default_set_param, no_exec

integer, parameter :: no_exec = -1        !< no stop or limit order in a bracket

!> a strategy parameter
type :: param_t
   character(len=32) :: name = ''
   real(kind=dp) :: value = 0
   logical :: is_int = .false.
end type param_t

interface param
   module procedure param_real, param_int
end interface param

!> an indicator: a line and the data feed that clocks it
type :: indicator_ref
   type(line_t) :: line
   integer :: data = 1
end type indicator_ref

!> a sizer: the size of an order without one (Sizer)
type, abstract :: sizer_t
contains
   procedure(sizer_get), deferred :: getsizing_
end type sizer_t

type :: sizer_box
   class(sizer_t), allocatable :: s
end type sizer_box

type :: analyzer_box
   class(analyzer_t), allocatable :: a
end type analyzer_box

!> a strategy (Strategy)
type, abstract :: strategy_t
   class(broker_t), pointer :: broker => null()
   type(data_feed), pointer :: datas(:) => null()
   integer :: id = 1
   integer :: len = 0                         !< bars seen (len(strategy))
   real(kind=dp) :: dt = 0                    !< the current date number
   type(indicator_ref), allocatable :: indicators(:)
   integer, allocatable :: minperiods(:)
   integer :: minperiod = 1, minperstatus = huge(1)
   type(order_t), allocatable :: orderspending(:), orders_hist(:)
   type(trade_t), allocatable :: trades(:)    !< all trades, in order of opening
   type(trade_t), allocatable :: tradespending(:)
   logical :: tradehistoryon = .false.
   class(sizer_t), allocatable :: sizer
   type(analyzer_box), allocatable :: analyzers(:)
   type(param_t), allocatable :: params(:)
   ! the Broker observer: cash and value after each bar
   real(kind=dp), allocatable :: hist_dt(:), hist_cash(:), hist_value(:)
   integer :: n_trades_made = 0
   logical :: opening = .false.               !< in next_open: indicators not yet advanced
contains
   procedure :: init => strategy_noop
   procedure :: start => strategy_noop
   procedure :: stop => strategy_noop
   procedure(strategy_proc), deferred :: next
   procedure :: prenext => strategy_noop
   procedure :: nextstart => strategy_nextstart
   procedure :: next_open => strategy_noop
   procedure :: prenext_open => strategy_noop
   procedure :: nextstart_open => strategy_nextstart_open
   procedure :: notify_order => strategy_notify_order
   procedure :: notify_trade => strategy_notify_trade
   procedure :: notify_cashvalue => strategy_notify_cashvalue
   procedure :: notify_fund => strategy_notify_fund
   procedure :: notify_timer => strategy_notify_timer
   procedure :: set_param => default_set_param
   procedure :: class_name => strategy_class_name
   procedure :: add_indicator => strategy_add_indicator
   procedure :: ind => strategy_ind
   procedure :: data => strategy_data
   procedure :: close => strategy_close
   procedure :: open => strategy_open
   procedure :: high => strategy_high
   procedure :: low => strategy_low
   procedure :: volume => strategy_volume
   procedure :: datetime => strategy_datetime
   procedure :: buy => strategy_buy
   procedure :: sell => strategy_sell
   procedure :: close_position => strategy_close_position
   procedure :: cancel => strategy_cancel
   procedure :: buy_bracket => strategy_buy_bracket
   procedure :: sell_bracket => strategy_sell_bracket
   procedure :: order_target_size => strategy_order_target_size
   procedure :: order_target_value => strategy_order_target_value
   procedure :: order_target_percent => strategy_order_target_percent
   procedure :: getposition => strategy_getposition
   procedure :: position_size => strategy_position_size
   procedure :: getsizing => strategy_getsizing
   procedure :: setsizer => strategy_setsizer
   procedure :: order => strategy_order
   procedure :: cash => strategy_cash
   procedure :: value => strategy_value
   procedure :: add_analyzer => strategy_add_analyzer
   procedure :: get_analyzer => strategy_get_analyzer
   ! the engine's hooks
   procedure :: run_start => strategy_run_start
   procedure :: run_oncepost => strategy_run_oncepost
   procedure :: run_oncepost_open => strategy_run_oncepost_open
   procedure :: run_stop => strategy_run_stop
   procedure :: addnotification => strategy_addnotification
   procedure :: getminperstatus => strategy_getminperstatus
end type strategy_t

abstract interface
   subroutine strategy_proc(self)
      import :: strategy_t
      class(strategy_t), intent(inout) :: self
   end subroutine strategy_proc
   real(kind=dp) function sizer_get(self, strategy, ci, cash, d, isbuy)
      import :: sizer_t, strategy_t, dp
      class(sizer_t), intent(inout) :: self
      class(strategy_t), intent(inout) :: strategy
      integer, intent(in) :: ci, d
      real(kind=dp), intent(in) :: cash
      logical, intent(in) :: isbuy
   end function sizer_get
end interface

!> a fixed size (FixedSize), in tranches if more than 1
type, extends(sizer_t) :: fixed_size
   real(kind=dp) :: stake = 1
   integer :: tranches = 1
contains
   procedure :: getsizing_ => fixed_size_get
end type fixed_size

!> a fixed size, doubled to reverse an open position (FixedReverser)
type, extends(sizer_t) :: fixed_reverser
   real(kind=dp) :: stake = 1
contains
   procedure :: getsizing_ => fixed_reverser_get
end type fixed_reverser

!> a size up to a target position (FixedSizeTarget)
type, extends(sizer_t) :: fixed_size_target
   real(kind=dp) :: stake = 1
   integer :: tranches = 1
contains
   procedure :: getsizing_ => fixed_size_target_get
end type fixed_size_target

!> a percent of the cash (PercentSizer; AllInSizer with percents 100; retint for
!> the Int versions)
type, extends(sizer_t) :: percent_sizer
   real(kind=dp) :: percents = 20
   logical :: retint = .false.
contains
   procedure :: getsizing_ => percent_sizer_get
end type percent_sizer

!> an analyzer (Analyzer): hooks called on each bar and notification
type, abstract :: analyzer_t
   class(strategy_t), pointer :: strategy => null()
   character(len=:), allocatable :: name
contains
   procedure :: start => an_noop
   procedure :: stop => an_noop
   procedure :: prenext => an_prenext
   procedure :: nextstart => an_nextstart
   procedure :: next => an_noop
   procedure :: notify_order => an_notify_order
   procedure :: notify_trade => an_notify_trade
   procedure :: notify_cashvalue => an_notify_cashvalue
   procedure :: notify_fund => an_notify_fund
   procedure :: hook_start => an_hook_start
   procedure :: hook_prenext => an_hook_prenext
   procedure :: hook_nextstart => an_hook_nextstart
   procedure :: hook_next => an_hook_next
   procedure :: hook_stop => an_hook_stop
   procedure :: hook_notify_order => an_hook_notify_order
   procedure :: hook_notify_trade => an_hook_notify_trade
   procedure :: hook_notify_cashvalue => an_hook_notify_cashvalue
   procedure :: hook_notify_fund => an_hook_notify_fund
end type analyzer_t

!> an analyzer of periods (TimeFrameAnalyzerBase): on_dt_over at the start of
!> each period of timeframe and compression (the data's by default)
type, abstract, extends(analyzer_t) :: timeframe_analyzer_t
   integer :: timeframe = 0, compression = 0
   logical :: doprenext = .true.
   real(kind=dp) :: dtcmp = -huge(1.0_dp), dtcmp1 = -huge(1.0_dp)
   real(kind=dp) :: dtkey = 0, dtkey1 = 0
   logical :: has_dtcmp = .false.
contains
   procedure :: on_dt_over => tf_noop
   procedure :: hook_start => tf_hook_start
   procedure :: hook_prenext => tf_hook_prenext
   procedure :: hook_nextstart => tf_hook_nextstart
   procedure :: hook_next => tf_hook_next
   procedure :: dt_over => tf_dt_over
   procedure :: get_dt_cmpkey => tf_get_dt_cmpkey
end type timeframe_analyzer_t

contains

type(param_t) function param_real(name, value) result(p)
character(len=*), intent(in) :: name
real(kind=dp), intent(in) :: value
p%name = name
p%value = value
end function param_real

type(param_t) function param_int(name, value) result(p)
character(len=*), intent(in) :: name
integer, intent(in) :: value
p%name = name
p%value = value
p%is_int = .true.
end function param_int

! ---------------------------------------------------------------- hooks

subroutine strategy_noop(self)
class(strategy_t), intent(inout) :: self
if (.false.) print *, self%id
end subroutine strategy_noop

subroutine strategy_nextstart(self)
class(strategy_t), intent(inout) :: self
call self%next()
end subroutine strategy_nextstart

subroutine strategy_nextstart_open(self)
class(strategy_t), intent(inout) :: self
call self%next_open()
end subroutine strategy_nextstart_open

subroutine strategy_notify_order(self, order)
class(strategy_t), intent(inout) :: self
type(order_t), intent(in) :: order
if (.false.) print *, self%id, order%ref
end subroutine strategy_notify_order

subroutine strategy_notify_trade(self, trade)
class(strategy_t), intent(inout) :: self
type(trade_t), intent(in) :: trade
if (.false.) print *, self%id, trade%ref
end subroutine strategy_notify_trade

subroutine strategy_notify_cashvalue(self, cash, value)
class(strategy_t), intent(inout) :: self
real(kind=dp), intent(in) :: cash, value
if (.false.) print *, self%id, cash, value
end subroutine strategy_notify_cashvalue

subroutine strategy_notify_fund(self, cash, value, fundvalue, shares)
class(strategy_t), intent(inout) :: self
real(kind=dp), intent(in) :: cash, value, fundvalue, shares
if (.false.) print *, self%id, cash, value, fundvalue, shares
end subroutine strategy_notify_fund

!> a timer fired (timer is the number of the timer, when its date number)
subroutine strategy_notify_timer(self, timer, when)
class(strategy_t), intent(inout) :: self
integer, intent(in) :: timer
real(kind=dp), intent(in) :: when
if (.false.) print *, self%id, timer, when
end subroutine strategy_notify_timer

!> set a parameter: override for a strategy with parameters and call
!> default_set_param for unknown names
subroutine default_set_param(self, name, value)
class(strategy_t), intent(inout) :: self
character(len=*), intent(in) :: name
real(kind=dp), intent(in) :: value
call bt_error("Strategy '"//self%class_name()//"' has no parameter '"//trim(name)//"'")
if (.false.) print *, value
end subroutine default_set_param

function strategy_class_name(self) result(s)
class(strategy_t), intent(in) :: self
character(len=:), allocatable :: s
s = 'Strategy'
if (.false.) print *, self%id
end function strategy_class_name

! ---------------------------------------------------------------- data access

!> declare an indicator line clocked by data feed d (1 by default): its number
integer function strategy_add_indicator(self, line, data) result(k)
class(strategy_t), intent(inout) :: self
type(line_t), intent(in) :: line
integer, intent(in), optional :: data
type(indicator_ref), allocatable :: tmp(:)
if (.not. allocated(self%indicators)) allocate (self%indicators(0))
k = size(self%indicators) + 1
allocate (tmp(k))
tmp(1:k - 1) = self%indicators
tmp(k)%line = line
tmp(k)%data = 1
if (present(data)) tmp(k)%data = data
call move_alloc(tmp, self%indicators)
end function strategy_add_indicator

!> the value of indicator k ago bars before the current bar of its data (ago 0
!> the current, -1 the previous, as ind[-1])
real(kind=dp) function strategy_ind(self, k, ago) result(v)
class(strategy_t), intent(in) :: self
integer, intent(in) :: k
integer, intent(in), optional :: ago
integer :: i
i = self%datas(self%indicators(k)%data)%idx
! in next_open (cheat on open) backtrader has not advanced the indicators yet
if (self%opening .and. self%datas(self%indicators(k)%data)%advanced) i = i - 1
if (present(ago)) i = i + ago
v = self%indicators(k)%line%at(i)
end function strategy_ind

function strategy_data(self, d) result(p)
class(strategy_t), intent(in) :: self
integer, intent(in), optional :: d
type(data_feed), pointer :: p
integer :: k
k = 1
if (present(d)) k = d
p => self%datas(k)
end function strategy_data

real(kind=dp) function strategy_close(self, ago, data)
class(strategy_t), intent(in) :: self
integer, intent(in), optional :: ago, data
integer :: d
d = 1
if (present(data)) d = data
strategy_close = self%datas(d)%close(ago)
end function strategy_close

real(kind=dp) function strategy_open(self, ago, data)
class(strategy_t), intent(in) :: self
integer, intent(in), optional :: ago, data
integer :: d
d = 1
if (present(data)) d = data
strategy_open = self%datas(d)%open(ago)
end function strategy_open

real(kind=dp) function strategy_high(self, ago, data)
class(strategy_t), intent(in) :: self
integer, intent(in), optional :: ago, data
integer :: d
d = 1
if (present(data)) d = data
strategy_high = self%datas(d)%high(ago)
end function strategy_high

real(kind=dp) function strategy_low(self, ago, data)
class(strategy_t), intent(in) :: self
integer, intent(in), optional :: ago, data
integer :: d
d = 1
if (present(data)) d = data
strategy_low = self%datas(d)%low(ago)
end function strategy_low

real(kind=dp) function strategy_volume(self, ago, data)
class(strategy_t), intent(in) :: self
integer, intent(in), optional :: ago, data
integer :: d
d = 1
if (present(data)) d = data
strategy_volume = self%datas(d)%volume(ago)
end function strategy_volume

real(kind=dp) function strategy_datetime(self, ago, data)
class(strategy_t), intent(in) :: self
integer, intent(in), optional :: ago, data
integer :: d
d = 1
if (present(data)) d = data
strategy_datetime = self%datas(d)%datetime(ago)
end function strategy_datetime

real(kind=dp) function strategy_cash(self)
class(strategy_t), intent(in) :: self
strategy_cash = self%broker%cash
end function strategy_cash

real(kind=dp) function strategy_value(self)
class(strategy_t), intent(in) :: self
strategy_value = self%broker%get_value()
end function strategy_value

!> a copy of order ref as it is now
type(order_t) function strategy_order(self, ref)
class(strategy_t), intent(in) :: self
integer, intent(in) :: ref
strategy_order = self%broker%orders(ref)
end function strategy_order

! ---------------------------------------------------------------- orders

type(position_t) function strategy_getposition(self, data) result(p)
class(strategy_t), intent(inout) :: self
integer, intent(in), optional :: data
integer :: d
d = 1
if (present(data)) d = data
p = self%broker%getposition(d)
end function strategy_getposition

real(kind=dp) function strategy_position_size(self, data) result(s)
class(strategy_t), intent(inout) :: self
integer, intent(in), optional :: data
type(position_t) :: p
p = self%getposition(data)
s = p%size
end function strategy_position_size

!> the sizer's size for an order on data feed d
real(kind=dp) function strategy_getsizing(self, data, isbuy) result(s)
class(strategy_t), intent(inout) :: self
integer, intent(in), optional :: data
logical, intent(in), optional :: isbuy
integer :: d
logical :: b
d = 1
if (present(data)) d = data
b = .true.
if (present(isbuy)) b = isbuy
if (.not. allocated(self%sizer)) allocate (self%sizer, source=fixed_size())
s = self%sizer%getsizing_(self, self%broker%getcommissioninfo(d), self%broker%cash, d, b)
end function strategy_getsizing

subroutine strategy_setsizer(self, sizer)
class(strategy_t), intent(inout) :: self
class(sizer_t), intent(in) :: sizer
if (allocated(self%sizer)) deallocate (self%sizer)
allocate (self%sizer, source=sizer)
end subroutine strategy_setsizer

!> place a buy order (Strategy.buy): data feed (1), size (the sizer's), price,
!> plimit, exectype (o_market), valid (a date number; valid_day for the end of the
!> day, valid_delta days), tradeid, oco (an order's ref), trailamount,
!> trailpercent, parent (a ref), transmit; order is its ref (0 if not placed)
subroutine strategy_buy(self, data, size, price, plimit, exectype, valid, valid_day, valid_delta, &
   tradeid, oco, trailamount, trailpercent, parent, transmit, coc, order)
class(strategy_t), intent(inout) :: self
integer, intent(in), optional :: data, exectype, tradeid, oco, parent
real(kind=dp), intent(in), optional :: size, price, plimit, valid, valid_delta, trailamount, &
   trailpercent
logical, intent(in), optional :: valid_day, transmit, coc
integer, intent(out), optional :: order
integer :: d, ref
real(kind=dp) :: s
d = 1
if (present(data)) d = data
if (present(size)) then
   s = size
else
   s = self%getsizing(d, .true.)
end if
ref = 0
if (s /= 0) ref = self%broker%buy(self%id, d, abs(s), price, plimit, exectype, valid, tradeid, &
   oco, trailamount, trailpercent, parent, transmit, valid_day=valid_day, &
   valid_delta=valid_delta, coc=coc)
if (present(order)) order = ref
end subroutine strategy_buy

!> place a sell order (see buy)
subroutine strategy_sell(self, data, size, price, plimit, exectype, valid, valid_day, &
   valid_delta, tradeid, oco, trailamount, trailpercent, parent, transmit, coc, order)
class(strategy_t), intent(inout) :: self
integer, intent(in), optional :: data, exectype, tradeid, oco, parent
real(kind=dp), intent(in), optional :: size, price, plimit, valid, valid_delta, trailamount, &
   trailpercent
logical, intent(in), optional :: valid_day, transmit, coc
integer, intent(out), optional :: order
integer :: d, ref
real(kind=dp) :: s
d = 1
if (present(data)) d = data
if (present(size)) then
   s = size
else
   s = self%getsizing(d, .false.)
end if
ref = 0
if (s /= 0) ref = self%broker%sell(self%id, d, abs(s), price, plimit, exectype, valid, tradeid, &
   oco, trailamount, trailpercent, parent, transmit, valid_day=valid_day, &
   valid_delta=valid_delta, coc=coc)
if (present(order)) order = ref
end subroutine strategy_sell

!> close the position in data feed d (all of it, or size) (Strategy.close)
subroutine strategy_close_position(self, data, size, price, exectype, order)
class(strategy_t), intent(inout) :: self
integer, intent(in), optional :: data, exectype
real(kind=dp), intent(in), optional :: size, price
integer, intent(out), optional :: order
integer :: d, ref
real(kind=dp) :: possize, s
d = 1
if (present(data)) d = data
possize = self%position_size(d)
s = possize
if (present(size)) s = size
s = abs(s)
ref = 0
if (possize > 0) then
   call self%sell(data=d, size=s, price=price, exectype=exectype, order=ref)
else if (possize < 0) then
   call self%buy(data=d, size=s, price=price, exectype=exectype, order=ref)
end if
if (present(order)) order = ref
end subroutine strategy_close_position

!> cancel an order
subroutine strategy_cancel(self, ref)
class(strategy_t), intent(inout) :: self
integer, intent(in) :: ref
logical :: ok
ok = self%broker%cancel(ref)
end subroutine strategy_cancel

!> a buy order with a stop-loss sell (stopprice, stopexec o_stop) and a
!> take-profit sell (limitprice, limitexec o_limit); no_exec leaves one out;
!> refs are the three orders' refs
subroutine strategy_buy_bracket(self, refs, data, size, price, plimit, exectype, valid, &
   valid_day, tradeid, trailamount, trailpercent, stopprice, stopexec, limitprice, limitexec)
class(strategy_t), intent(inout) :: self
integer, intent(out) :: refs(3)
integer, intent(in), optional :: data, exectype, tradeid, stopexec, limitexec
real(kind=dp), intent(in), optional :: size, price, plimit, valid, trailamount, trailpercent, &
   stopprice, limitprice
logical, intent(in), optional :: valid_day
call bracket(self, .true., refs, data, size, price, plimit, exectype, valid, valid_day, &
   tradeid, trailamount, trailpercent, stopprice, stopexec, limitprice, limitexec)
end subroutine strategy_buy_bracket

subroutine strategy_sell_bracket(self, refs, data, size, price, plimit, exectype, valid, &
   valid_day, tradeid, trailamount, trailpercent, stopprice, stopexec, limitprice, limitexec)
class(strategy_t), intent(inout) :: self
integer, intent(out) :: refs(3)
integer, intent(in), optional :: data, exectype, tradeid, stopexec, limitexec
real(kind=dp), intent(in), optional :: size, price, plimit, valid, trailamount, trailpercent, &
   stopprice, limitprice
logical, intent(in), optional :: valid_day
call bracket(self, .false., refs, data, size, price, plimit, exectype, valid, valid_day, &
   tradeid, trailamount, trailpercent, stopprice, stopexec, limitprice, limitexec)
end subroutine strategy_sell_bracket

subroutine bracket(self, isbuy, refs, data, size, price, plimit, exectype, valid, valid_day, &
   tradeid, trailamount, trailpercent, stopprice, stopexec, limitprice, limitexec)
class(strategy_t), intent(inout) :: self
logical, intent(in) :: isbuy
integer, intent(out) :: refs(3)
integer, intent(in), optional :: data, exectype, tradeid, stopexec, limitexec
real(kind=dp), intent(in), optional :: size, price, plimit, valid, trailamount, trailpercent, &
   stopprice, limitprice
logical, intent(in), optional :: valid_day
integer :: ex, sx, lx
real(kind=dp) :: osize
ex = o_limit; sx = o_stop; lx = o_limit
if (present(exectype)) ex = exectype
if (present(stopexec)) sx = stopexec
if (present(limitexec)) lx = limitexec
refs = 0
if (isbuy) then
   call self%buy(data=data, size=size, price=price, plimit=plimit, exectype=ex, valid=valid, &
      valid_day=valid_day, tradeid=tradeid, trailamount=trailamount, trailpercent=trailpercent, &
      transmit=(lx == no_exec .and. sx == no_exec), order=refs(1))
else
   call self%sell(data=data, size=size, price=price, plimit=plimit, exectype=ex, valid=valid, &
      valid_day=valid_day, tradeid=tradeid, trailamount=trailamount, trailpercent=trailpercent, &
      transmit=(lx == no_exec .and. sx == no_exec), order=refs(1))
end if
if (refs(1) == 0) return
osize = self%broker%orders(refs(1))%size
if (sx /= no_exec) then
   if (isbuy) then
      call self%sell(data=data, size=osize, price=stopprice, exectype=sx, valid=valid, &
         valid_day=valid_day, tradeid=tradeid, parent=refs(1), transmit=(lx == no_exec), &
         order=refs(2))
   else
      call self%buy(data=data, size=osize, price=stopprice, exectype=sx, valid=valid, &
         valid_day=valid_day, tradeid=tradeid, parent=refs(1), transmit=(lx == no_exec), &
         order=refs(2))
   end if
end if
if (lx /= no_exec) then
   if (isbuy) then
      call self%sell(data=data, size=osize, price=limitprice, exectype=lx, valid=valid, &
         valid_day=valid_day, tradeid=tradeid, parent=refs(1), transmit=.true., order=refs(3))
   else
      call self%buy(data=data, size=osize, price=limitprice, exectype=lx, valid=valid, &
         valid_day=valid_day, tradeid=tradeid, parent=refs(1), transmit=.true., order=refs(3))
   end if
end if
end subroutine bracket

!> an order to bring the position to target units
subroutine strategy_order_target_size(self, target, data, order)
class(strategy_t), intent(inout) :: self
real(kind=dp), intent(in) :: target
integer, intent(in), optional :: data
integer, intent(out), optional :: order
integer :: d, ref
real(kind=dp) :: possize
d = 1
if (present(data)) d = data
possize = self%position_size(d)
ref = 0
if (target == 0 .and. possize /= 0) then
   call self%close_position(data=d, size=possize, order=ref)
else if (target > possize) then
   call self%buy(data=d, size=target - possize, order=ref)
else if (target < possize) then
   call self%sell(data=d, size=possize - target, order=ref)
end if
if (present(order)) order = ref
end subroutine strategy_order_target_size

!> an order to bring the position's value to target (at price, the close by default)
subroutine strategy_order_target_value(self, target, data, price, order)
class(strategy_t), intent(inout) :: self
real(kind=dp), intent(in) :: target
integer, intent(in), optional :: data
real(kind=dp), intent(in), optional :: price
integer, intent(out), optional :: order
integer :: d, ref, ci
real(kind=dp) :: possize, value, p, s
d = 1
if (present(data)) d = data
possize = self%position_size(d)
ref = 0
if (target == 0 .and. possize /= 0) then
   call self%close_position(data=d, size=possize, price=price, order=ref)
else
   value = self%broker%get_value_datas([d])
   ci = self%broker%getcommissioninfo(d)
   p = self%datas(d)%close()
   if (present(price)) p = price
   if (target > value) then
      s = self%broker%comminfos(ci)%getsize(p, target - value)
      call self%buy(data=d, size=s, price=p, order=ref)
   else if (target < value) then
      s = self%broker%comminfos(ci)%getsize(p, value - target)
      call self%sell(data=d, size=s, price=p, order=ref)
   end if
end if
if (present(order)) order = ref
end subroutine strategy_order_target_value

!> an order to bring the position's value to target (a fraction) of the portfolio
subroutine strategy_order_target_percent(self, target, data, order)
class(strategy_t), intent(inout) :: self
real(kind=dp), intent(in) :: target
integer, intent(in), optional :: data
integer, intent(out), optional :: order
integer :: d
real(kind=dp) :: possize
d = 1
if (present(data)) d = data
possize = self%position_size(d)
call self%order_target_value(target*self%broker%get_value(), data=d, order=order)
if (.false.) print *, possize
end subroutine strategy_order_target_percent

! ---------------------------------------------------------------- analyzers

subroutine strategy_add_analyzer(self, a, name)
class(strategy_t), intent(inout), target :: self
class(analyzer_t), intent(in) :: a
character(len=*), intent(in), optional :: name
type(analyzer_box), allocatable :: tmp(:)
integer :: k
if (.not. allocated(self%analyzers)) allocate (self%analyzers(0))
k = size(self%analyzers)
allocate (tmp(k + 1))
do k = 1, size(self%analyzers)
   call move_alloc(self%analyzers(k)%a, tmp(k)%a)
end do
allocate (tmp(k)%a, source=a)
if (present(name)) tmp(k)%a%name = name
call move_alloc(tmp, self%analyzers)
end subroutine strategy_add_analyzer

!> the analyzer named name (or number k)
function strategy_get_analyzer(self, name) result(p)
class(strategy_t), intent(in), target :: self
character(len=*), intent(in) :: name
class(analyzer_t), pointer :: p
integer :: k
p => null()
do k = 1, size(self%analyzers)
   if (allocated(self%analyzers(k)%a%name)) then
      if (self%analyzers(k)%a%name == name) then
         p => self%analyzers(k)%a
         return
      end if
   end if
end do
end function strategy_get_analyzer

! ---------------------------------------------------------------- the engine

!> the minimum periods per data feed (_periodset) and the start of analyzers
subroutine strategy_run_start(self)
class(strategy_t), intent(inout), target :: self
integer :: k, d
allocate (self%minperiods(size(self%datas)))
do d = 1, size(self%datas)
   self%minperiods(d) = self%datas(d)%minperiod
end do
if (allocated(self%indicators)) then
   do k = 1, size(self%indicators)
      d = self%indicators(k)%data
      self%minperiods(d) = max(self%minperiods(d), self%indicators(k)%line%minperiod)
      self%minperiod = max(self%minperiod, self%indicators(k)%line%minperiod)
   end do
end if
! as backtrader: a data feed with indicators takes the largest of their minimum
! periods, one without keeps its own
if (.not. allocated(self%analyzers)) allocate (self%analyzers(0))
do k = 1, size(self%analyzers)
   self%analyzers(k)%a%strategy => self
   call self%analyzers(k)%a%hook_start()
end do
self%minperstatus = huge(1)
allocate (self%orderspending(0), self%orders_hist(0), self%tradespending(0))
if (.not. allocated(self%trades)) allocate (self%trades(0))
allocate (self%hist_dt(0), self%hist_cash(0), self%hist_value(0))
if (.not. allocated(self%sizer)) allocate (self%sizer, source=fixed_size())
call self%start()
end subroutine strategy_run_start

integer function strategy_getminperstatus(self) result(s)
class(strategy_t), intent(inout) :: self
integer :: d
s = -huge(1)
do d = 1, size(self%datas)
   s = max(s, self%minperiods(d) - self%datas(d)%len())
end do
self%minperstatus = s
end function strategy_getminperstatus

!> an order notification from the broker (_addnotification): update the trades
subroutine strategy_addnotification(self, order)
class(strategy_t), intent(inout) :: self
type(order_t), intent(in) :: order
integer :: d, k, t, b
logical :: found
if (.not. order%simulated) self%orderspending = [self%orderspending, order]
if (order%executed%size == 0) return
d = order%data
! the last trade of the data feed and tradeid
t = 0
found = .false.
do k = size(self%trades), 1, -1
   if (self%trades(k)%data == d .and. self%trades(k)%tradeid == order%tradeid) then
      t = k
      found = .true.
      exit
   end if
end do
if (.not. found) call new_trade()
do b = order%executed%p1 + 1, order%executed%p2
   associate (ex => order%executed%exbits(b))
      if (ex%closed /= 0) then
         call trade_update(self%trades(t), order, ex%closed, ex%price, ex%closedvalue, &
            ex%closedcomm, ex%pnl)
         if (self%trades(t)%isclosed) self%tradespending = [self%tradespending, self%trades(t)]
      end if
      if (ex%opened /= 0) then
         if (self%trades(t)%isclosed) call new_trade()
         call trade_update(self%trades(t), order, ex%opened, ex%price, ex%openedvalue, &
            ex%openedcomm, ex%pnl)
         if (self%trades(t)%isclosed) self%tradespending = [self%tradespending, self%trades(t)]
      end if
      if (self%trades(t)%justopened) self%tradespending = [self%tradespending, self%trades(t)]
   end associate
end do
contains
subroutine new_trade()
type(trade_t) :: tr
self%n_trades_made = self%n_trades_made + 1
tr%ref = self%n_trades_made
tr%data = d
tr%tradeid = order%tradeid
tr%historyon = self%tradehistoryon
allocate (tr%history(0))
self%trades = [self%trades, tr]
t = size(self%trades)
end subroutine new_trade
subroutine trade_update(tr, o, size, price, value, commission, pnl_in)
type(trade_t), intent(inout) :: tr
type(order_t), intent(in) :: o
real(kind=dp), intent(in) :: size, price, value, commission, pnl_in
real(kind=dp) :: oldsize, pnl
type(trade_history_t) :: h
if (size == 0) return
tr%commission = tr%commission + commission
oldsize = tr%size
tr%size = tr%size + size
tr%justopened = oldsize == 0 .and. size /= 0
if (tr%justopened) then
   tr%baropen = self%datas(d)%len()
   tr%dtopen = merge(0.0_dp, self%datas(d)%datetime(), o%simulated)
   tr%long = tr%size > 0
end if
tr%isopen = tr%size /= 0
tr%barlen = self%datas(d)%len() - tr%baropen
tr%isclosed = oldsize /= 0 .and. tr%size == 0
if (tr%isclosed) then
   tr%isopen = .false.
   tr%barclose = self%datas(d)%len()
   tr%dtclose = self%datas(d)%datetime()
   tr%status = trade_closed
else if (tr%isopen) then
   tr%status = trade_open
end if
if (abs(tr%size) > abs(oldsize)) then
   tr%price = (oldsize*tr%price + size*price)/tr%size
   pnl = 0
else
   pnl = self%broker%comminfos(o%comminfo)%profitandloss(-size, tr%price, price)
end if
tr%pnl = tr%pnl + pnl
tr%pnlcomm = tr%pnl - tr%commission
tr%value = self%broker%comminfos(o%comminfo)%getvaluesize(tr%size, tr%price)
if (tr%historyon) then
   h%status = tr%status
   h%dt = merge(0.0_dp, self%datas(d)%datetime(), o%simulated)
   h%barlen = tr%barlen
   h%size = tr%size
   h%price = tr%price
   h%value = tr%value
   h%pnl = tr%pnl
   h%pnlcomm = tr%pnlcomm
   h%order = o%ref
   h%ev_size = size
   h%ev_price = price
   h%ev_commission = commission
   tr%history = [tr%history, h]
end if
if (.false.) print *, value, pnl_in
end subroutine trade_update
end subroutine strategy_addnotification

!> deliver the notifications to the strategy and analyzers (_notify)
subroutine notify_all(self)
class(strategy_t), intent(inout) :: self
integer :: k, j
real(kind=dp) :: cash, value
do k = 1, size(self%orderspending)
   if (self%orderspending(k)%exectype /= o_historical .or. self%orderspending(k)%histnotify) &
      call self%notify_order(self%orderspending(k))
   do j = 1, size(self%analyzers)
      call self%analyzers(j)%a%hook_notify_order(self%orderspending(k))
   end do
end do
do k = 1, size(self%tradespending)
   call self%notify_trade(self%tradespending(k))
   do j = 1, size(self%analyzers)
      call self%analyzers(j)%a%hook_notify_trade(self%tradespending(k))
   end do
end do
cash = self%broker%cash
value = self%broker%get_value()
call self%notify_cashvalue(cash, value)
call self%notify_fund(cash, value, self%broker%fundval, self%broker%fundshares)
do j = 1, size(self%analyzers)
   call self%analyzers(j)%a%hook_notify_cashvalue(cash, value)
   call self%analyzers(j)%a%hook_notify_fund(cash, value, self%broker%fundval, &
      self%broker%fundshares)
end do
end subroutine notify_all

!> the strategy's step after the broker's (_oncepost)
subroutine strategy_run_oncepost(self, dt0)
class(strategy_t), intent(inout) :: self
real(kind=dp), intent(in) :: dt0
integer :: s, j
self%len = self%len + 1
self%dt = dt0
call notify_all(self)
s = self%getminperstatus()
if (s < 0) then
   call self%next()
else if (s == 0) then
   call self%nextstart()
else
   call self%prenext()
end if
do j = 1, size(self%analyzers)
   if (s < 0) then
      call self%analyzers(j)%a%hook_next()
   else if (s == 0) then
      call self%analyzers(j)%a%hook_nextstart()
   else
      call self%analyzers(j)%a%hook_prenext()
   end if
end do
! the Broker observer
self%hist_dt = [self%hist_dt, dt0]
self%hist_cash = [self%hist_cash, self%broker%cash]
self%hist_value = [self%hist_value, self%broker%get_value()]
! clear
self%orders_hist = [self%orders_hist, self%orderspending]
deallocate (self%orderspending, self%tradespending)
allocate (self%orderspending(0), self%tradespending(0))
end subroutine strategy_run_oncepost

!> the cheat-on-open step, before the broker's (_oncepost_open)
subroutine strategy_run_oncepost_open(self)
class(strategy_t), intent(inout) :: self
self%opening = .true.
if (self%minperstatus < 0) then
   call self%next_open()
else if (self%minperstatus == 0) then
   call self%nextstart_open()
else
   call self%prenext_open()
end if
self%opening = .false.
end subroutine strategy_run_oncepost_open

subroutine strategy_run_stop(self)
class(strategy_t), intent(inout) :: self
integer :: j
call self%stop()
do j = 1, size(self%analyzers)
   call self%analyzers(j)%a%hook_stop()
end do
end subroutine strategy_run_stop

! ---------------------------------------------------------------- sizers

real(kind=dp) function fixed_size_get(self, strategy, ci, cash, d, isbuy) result(s)
class(fixed_size), intent(inout) :: self
class(strategy_t), intent(inout) :: strategy
integer, intent(in) :: ci, d
real(kind=dp), intent(in) :: cash
logical, intent(in) :: isbuy
if (self%tranches > 1) then
   s = abs(aint(self%stake/self%tranches))
else
   s = self%stake
end if
if (.false.) print *, strategy%id, ci, cash, d, isbuy
end function fixed_size_get

real(kind=dp) function fixed_reverser_get(self, strategy, ci, cash, d, isbuy) result(s)
class(fixed_reverser), intent(inout) :: self
class(strategy_t), intent(inout) :: strategy
integer, intent(in) :: ci, d
real(kind=dp), intent(in) :: cash
logical, intent(in) :: isbuy
type(position_t) :: p
p = strategy%getposition(d)
s = self%stake*(1 + merge(1, 0, p%size /= 0))
if (.false.) print *, ci, cash, isbuy
end function fixed_reverser_get

real(kind=dp) function fixed_size_target_get(self, strategy, ci, cash, d, isbuy) result(s)
class(fixed_size_target), intent(inout) :: self
class(strategy_t), intent(inout) :: strategy
integer, intent(in) :: ci, d
real(kind=dp), intent(in) :: cash
logical, intent(in) :: isbuy
type(position_t) :: p
if (self%tranches > 1) then
   p = strategy%getposition(1)
   s = min(p%size + abs(aint(self%stake/self%tranches)), self%stake)
else
   s = self%stake
end if
if (.false.) print *, ci, cash, d, isbuy
end function fixed_size_target_get

real(kind=dp) function percent_sizer_get(self, strategy, ci, cash, d, isbuy) result(s)
class(percent_sizer), intent(inout) :: self
class(strategy_t), intent(inout) :: strategy
integer, intent(in) :: ci, d
real(kind=dp), intent(in) :: cash
logical, intent(in) :: isbuy
type(position_t) :: p
p = strategy%broker%getposition(d)
if (p%size == 0) then
   s = cash/strategy%datas(d)%close()*(self%percents/100)
else
   s = p%size
end if
if (self%retint) s = aint(s)
if (.false.) print *, ci, isbuy
end function percent_sizer_get

! ---------------------------------------------------------------- analyzer base

subroutine an_noop(self)
class(analyzer_t), intent(inout) :: self
if (.false.) print *, allocated(self%name)
end subroutine an_noop

subroutine tf_noop(self)
class(timeframe_analyzer_t), intent(inout) :: self
if (.false.) print *, self%timeframe
end subroutine tf_noop

subroutine an_prenext(self)
class(analyzer_t), intent(inout) :: self
call self%next()
end subroutine an_prenext

subroutine an_nextstart(self)
class(analyzer_t), intent(inout) :: self
call self%next()
end subroutine an_nextstart

subroutine an_notify_order(self, order)
class(analyzer_t), intent(inout) :: self
type(order_t), intent(in) :: order
if (.false.) print *, allocated(self%name), order%ref
end subroutine an_notify_order

subroutine an_notify_trade(self, trade)
class(analyzer_t), intent(inout) :: self
type(trade_t), intent(in) :: trade
if (.false.) print *, allocated(self%name), trade%ref
end subroutine an_notify_trade

subroutine an_notify_cashvalue(self, cash, value)
class(analyzer_t), intent(inout) :: self
real(kind=dp), intent(in) :: cash, value
if (.false.) print *, allocated(self%name), cash, value
end subroutine an_notify_cashvalue

subroutine an_notify_fund(self, cash, value, fundvalue, shares)
class(analyzer_t), intent(inout) :: self
real(kind=dp), intent(in) :: cash, value, fundvalue, shares
if (.false.) print *, allocated(self%name), cash, value, fundvalue, shares
end subroutine an_notify_fund

subroutine an_hook_start(self)
class(analyzer_t), intent(inout) :: self
call self%start()
end subroutine an_hook_start

subroutine an_hook_prenext(self)
class(analyzer_t), intent(inout) :: self
call self%prenext()
end subroutine an_hook_prenext

subroutine an_hook_nextstart(self)
class(analyzer_t), intent(inout) :: self
call self%nextstart()
end subroutine an_hook_nextstart

subroutine an_hook_next(self)
class(analyzer_t), intent(inout) :: self
call self%next()
end subroutine an_hook_next

subroutine an_hook_stop(self)
class(analyzer_t), intent(inout) :: self
call self%stop()
end subroutine an_hook_stop

subroutine an_hook_notify_order(self, order)
class(analyzer_t), intent(inout) :: self
type(order_t), intent(in) :: order
call self%notify_order(order)
end subroutine an_hook_notify_order

subroutine an_hook_notify_trade(self, trade)
class(analyzer_t), intent(inout) :: self
type(trade_t), intent(in) :: trade
call self%notify_trade(trade)
end subroutine an_hook_notify_trade

subroutine an_hook_notify_cashvalue(self, cash, value)
class(analyzer_t), intent(inout) :: self
real(kind=dp), intent(in) :: cash, value
call self%notify_cashvalue(cash, value)
end subroutine an_hook_notify_cashvalue

subroutine an_hook_notify_fund(self, cash, value, fundvalue, shares)
class(analyzer_t), intent(inout) :: self
real(kind=dp), intent(in) :: cash, value, fundvalue, shares
call self%notify_fund(cash, value, fundvalue, shares)
end subroutine an_hook_notify_fund

! ---------------------------------------------------------------- periods

subroutine tf_hook_start(self)
class(timeframe_analyzer_t), intent(inout) :: self
if (self%timeframe == 0) self%timeframe = self%strategy%datas(1)%timeframe
if (self%compression == 0) self%compression = self%strategy%datas(1)%compression
! datetime.datetime.min: year 1, January 1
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

!> whether the strategy's date starts a new period (_dt_over)
logical function tf_dt_over(self) result(over)
class(timeframe_analyzer_t), intent(inout) :: self
real(kind=dp) :: dtcmp, dtkey
if (self%timeframe == tf_notimeframe) then
   dtcmp = real(huge(1), dp)
   dtkey = huge(1.0_dp)
else
   call self%get_dt_cmpkey(self%strategy%dt, dtcmp, dtkey)
end if
over = .false.
if (.not. self%has_dtcmp .or. dtcmp > self%dtcmp) then
   self%dtkey1 = self%dtkey
   self%dtkey = dtkey
   self%dtcmp1 = self%dtcmp
   self%dtcmp = dtcmp
   self%has_dtcmp = .true.
   over = .true.
end if
end function tf_dt_over

!> the comparison value and key (a date number) of the period of date number dt
!> (_get_dt_cmpkey): years, months, weeks (ISO), days or parts of a day
subroutine tf_get_dt_cmpkey(self, dt, dtcmp, dtkey)
class(timeframe_analyzer_t), intent(in) :: self
real(kind=dp), intent(in) :: dt
real(kind=dp), intent(out) :: dtcmp, dtkey
integer :: y, m, d, hh, mm, ss, us, iy, iw, id, o, point, ph, pm, ps, extradays
call num2date(dt, y, m, d, hh, mm, ss, us)
select case (self%timeframe)
case (tf_years)
   dtcmp = y
   dtkey = date2num(y, 12, 31)
case (tf_months)
   dtcmp = y*100 + m
   dtkey = date2num(y, m, days_in_month(y, m))
case (tf_weeks)
   o = ordinal(y, m, d)
   call isocalendar(o, iy, iw, id)
   dtcmp = iy*100 + iw
   call from_ordinal(o + 7 - id, y, m, d)
   dtkey = date2num(y, m, d)
case (tf_days)
   dtcmp = y*10000 + m*100 + d
   dtkey = date2num(y, m, d)
case default
   point = hh*60 + mm
   if (self%timeframe < tf_minutes) point = point*60 + ss
   point = point/self%compression
   point = point + 1
   point = point*self%compression
   if (self%timeframe == tf_minutes) then
      ph = point/60; pm = mod(point, 60); ps = 0
   else
      ph = point/3600; pm = mod(point, 3600); ps = mod(pm, 60); pm = pm/60
   end if
   extradays = 0
   if (ph > 23) then
      extradays = ph/24
      ph = mod(ph, 24)
   end if
   o = ordinal(y, m, d) + extradays
   call from_ordinal(o, y, m, d)
   dtcmp = date2num(y, m, d, ph, pm, ps, 0)
   if (self%timeframe == tf_minutes) then
      dtcmp = dtcmp - 1.0_dp/1440
   else
      dtcmp = dtcmp - 1.0_dp/86400
   end if
   dtkey = dtcmp
end select
end subroutine tf_get_dt_cmpkey

end module bt_strategy
