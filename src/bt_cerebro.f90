!> The engine of fbacktrader (backtrader's Cerebro): data feeds, a broker and
!> strategies, run bar by bar as backtrader's default (preloaded) mode runs them:
!> data feeds advance to the earliest next date, the broker executes the pending
!> orders, then each strategy is notified and decides.
module bt_cerebro
use bt_base
use bt_feed
use bt_broker
use bt_strategy
use bt_resample
implicit none
private
public :: cerebro_t, strategy_box, opt_param, opt_values

type :: strategy_box
   class(strategy_t), allocatable :: s
end type strategy_box

!> the values of a parameter for optstrategy
type :: opt_param
   character(len=32) :: name = ''
   real(kind=dp), allocatable :: values(:)
   logical :: is_int = .true.
end type opt_param

interface opt_values
   module procedure opt_values_int, opt_values_real
end interface opt_values

!> the engine (Cerebro)
type :: cerebro_t
   type(data_feed), allocatable :: datas(:)
   type(broker_t) :: broker
   type(strategy_box), allocatable :: strats(:)
   type(analyzer_box), allocatable :: analyzers(:)
   class(sizer_t), allocatable :: sizer
   logical :: cheat_on_open = .false., broker_coo = .true., tradehistory = .false.
   type(timer_t), allocatable :: timers(:)      !< the engine's timers
   type(trading_calendar), allocatable :: calendar
   type(timer_t), allocatable :: run_timers(:)
contains
   procedure :: resampledata => cerebro_resampledata
   procedure :: replaydata => cerebro_replaydata
   procedure :: add_timer => cerebro_add_timer
   procedure :: addcalendar => cerebro_addcalendar
   procedure :: optstrategy => cerebro_optstrategy
   procedure :: adddata => cerebro_adddata
   procedure :: addstrategy => cerebro_addstrategy
   procedure :: addanalyzer => cerebro_addanalyzer
   procedure :: addsizer => cerebro_addsizer
   procedure :: run => cerebro_run
   procedure :: strategy => cerebro_strategy
end type cerebro_t

contains

type(opt_param) function opt_values_int(name, values) result(p)
character(len=*), intent(in) :: name
integer, intent(in) :: values(:)
p%name = name
p%values = real(values, dp)
p%is_int = .true.
end function opt_values_int

type(opt_param) function opt_values_real(name, values) result(p)
character(len=*), intent(in) :: name
real(kind=dp), intent(in) :: values(:)
p%name = name
p%values = values
p%is_int = .false.
end function opt_values_real

!> add data feed d resampled to timeframe and compression (resampledata)
subroutine cerebro_resampledata(self, d, timeframe, compression, name, bar2edge, adjbartime, &
   rightedge, boundoff, takelate)
class(cerebro_t), intent(inout) :: self
type(data_feed), intent(in) :: d
integer, intent(in) :: timeframe
integer, intent(in), optional :: compression, boundoff
character(len=*), intent(in), optional :: name
logical, intent(in), optional :: bar2edge, adjbartime, rightedge, takelate
type(data_feed) :: src, r
integer :: k
src = d
if (.not. allocated(src%calendar) .and. allocated(self%calendar)) src%calendar = self%calendar
r = resample_data(src, timeframe, compression, bar2edge, adjbartime, rightedge, boundoff, &
   takelate)
! a feed already in the run is resampled as a clone (fed by it, bar by bar)
if (allocated(self%datas)) then
   do k = 1, size(self%datas)
      if (same_feed(self%datas(k), d)) then
         r%rs_parent = k
         exit
      end if
   end do
end if
call self%adddata(r, name)
contains
logical function same_feed(a, b)
type(data_feed), intent(in) :: a, b
same_feed = .false.
if (a%resampling .or. a%n() /= b%n()) return
same_feed = all(a%v_dt == b%v_dt) .and. all(a%v_close == b%v_close)
end function same_feed
end subroutine cerebro_resampledata

!> add data feed d replayed in timeframe and compression (replaydata)
subroutine cerebro_replaydata(self, d, timeframe, compression, name, bar2edge, rightedge, &
   boundoff, takelate)
class(cerebro_t), intent(inout) :: self
type(data_feed), intent(in) :: d
integer, intent(in) :: timeframe
integer, intent(in), optional :: compression, boundoff
character(len=*), intent(in), optional :: name
logical, intent(in), optional :: bar2edge, rightedge, takelate
type(data_feed) :: src
src = d
if (.not. allocated(src%calendar) .and. allocated(self%calendar)) src%calendar = self%calendar
call self%adddata(replay_data(src, timeframe, compression, bar2edge, rightedge, boundoff, &
   takelate), name)
end subroutine cerebro_replaydata

!> add a timer of the engine (cerebro.add_timer); with strats, notified to every
!> strategy; returns its number: 1001 for the first, 1002, ...
integer function cerebro_add_timer(self, when, when_kind, offset, repeat, weekdays, weekcarry, &
   monthdays, monthcarry, cheat, strats) result(tid)
class(cerebro_t), intent(inout) :: self
integer, intent(in), optional :: when(:), when_kind, weekdays(:), monthdays(:)
real(kind=dp), intent(in), optional :: offset, repeat
logical, intent(in), optional :: weekcarry, monthcarry, cheat, strats
type(timer_t) :: t
if (.not. allocated(self%timers)) allocate (self%timers(0))
t = make_timer(when, when_kind, offset, repeat, weekdays, weekcarry, monthdays, monthcarry, &
   cheat, strats)
t%owner = 0
tid = 1000 + size(self%timers) + 1
t%tid = tid
self%timers = [self%timers, t]
end function cerebro_add_timer

!> a trading calendar for the data feeds without their own
subroutine cerebro_addcalendar(self, cal)
class(cerebro_t), intent(inout) :: self
type(trading_calendar), intent(in) :: cal
self%calendar = cal
end subroutine cerebro_addcalendar

!> run strategy s with every combination of the parameters in grid
!> (optstrategy), the first parameter varying slowest; results are the strategies
!> after their runs, with their analyzers and histories
subroutine cerebro_optstrategy(self, s, grid, results)
class(cerebro_t), intent(inout), target :: self
class(strategy_t), intent(in) :: s
type(opt_param), intent(in) :: grid(:)
type(strategy_box), allocatable, intent(out) :: results(:)
type(param_t), allocatable :: p(:)
integer, allocatable :: pos(:)
integer :: total, k, j
real(kind=dp) :: cash
total = 1
do j = 1, size(grid)
   total = total*size(grid(j)%values)
end do
allocate (results(total), pos(size(grid)), p(size(grid)))
pos = 1
cash = self%broker%p_cash
do k = 1, total
   do j = 1, size(grid)
      p(j)%name = grid(j)%name
      p(j)%value = grid(j)%values(pos(j))
      p(j)%is_int = grid(j)%is_int
   end do
   if (allocated(self%strats)) deallocate (self%strats)
   call self%addstrategy(s, p)
   self%broker%p_cash = cash
   call self%run()
   call move_alloc(self%strats(1)%s, results(k)%s)
   do j = size(grid), 1, -1
      pos(j) = pos(j) + 1
      if (pos(j) <= size(grid(j)%values)) exit
      pos(j) = 1
   end do
end do
deallocate (self%strats)
end subroutine cerebro_optstrategy

!> add a data feed (named name if given)
subroutine cerebro_adddata(self, d, name)
class(cerebro_t), intent(inout) :: self
type(data_feed), intent(in) :: d
character(len=*), intent(in), optional :: name
type(data_feed), allocatable :: tmp(:)
integer :: n
if (.not. allocated(self%datas)) allocate (self%datas(0))
n = size(self%datas)
allocate (tmp(n + 1))
tmp(1:n) = self%datas
tmp(n + 1) = d
if (present(name)) tmp(n + 1)%name = name
call move_alloc(tmp, self%datas)
end subroutine cerebro_adddata

!> add a strategy, with parameters
subroutine cerebro_addstrategy(self, s, params)
class(cerebro_t), intent(inout) :: self
class(strategy_t), intent(in) :: s
type(param_t), intent(in), optional :: params(:)
type(strategy_box), allocatable :: tmp(:)
integer :: n, k
if (.not. allocated(self%strats)) allocate (self%strats(0))
n = size(self%strats)
allocate (tmp(n + 1))
do k = 1, n
   call move_alloc(self%strats(k)%s, tmp(k)%s)
end do
allocate (tmp(n + 1)%s, source=s)
if (present(params)) then
   tmp(n + 1)%s%params = params
   do k = 1, size(params)
      call tmp(n + 1)%s%set_param(trim(params(k)%name), params(k)%value)
   end do
end if
call move_alloc(tmp, self%strats)
end subroutine cerebro_addstrategy

!> add an analyzer to every strategy
subroutine cerebro_addanalyzer(self, a, name)
class(cerebro_t), intent(inout) :: self
class(analyzer_t), intent(in) :: a
character(len=*), intent(in) :: name
type(analyzer_box), allocatable :: tmp(:)
integer :: n, k
if (.not. allocated(self%analyzers)) allocate (self%analyzers(0))
n = size(self%analyzers)
allocate (tmp(n + 1))
do k = 1, n
   call move_alloc(self%analyzers(k)%a, tmp(k)%a)
end do
allocate (tmp(n + 1)%a, source=a)
tmp(n + 1)%a%name = name
call move_alloc(tmp, self%analyzers)
end subroutine cerebro_addanalyzer

subroutine cerebro_addsizer(self, sizer)
class(cerebro_t), intent(inout) :: self
class(sizer_t), intent(in) :: sizer
if (allocated(self%sizer)) deallocate (self%sizer)
allocate (self%sizer, source=sizer)
end subroutine cerebro_addsizer

function cerebro_strategy(self, k) result(p)
class(cerebro_t), intent(in), target :: self
integer, intent(in), optional :: k
class(strategy_t), pointer :: p
integer :: i
i = 1
if (present(k)) i = k
p => self%strats(i)%s
end function cerebro_strategy

!> run the backtest
subroutine cerebro_run(self)
class(cerebro_t), intent(inout), target :: self
integer :: k, j, d, nd
integer, allocatable :: order(:)
real(kind=dp) :: dt0, dti
type(order_t) :: o
if (.not. allocated(self%datas)) call bt_error('no data feeds')
if (.not. allocated(self%strats)) call bt_error('no strategies')
nd = size(self%datas)
do d = 1, nd
   self%datas(d)%idx = 0
end do
if (self%cheat_on_open .and. self%broker_coo) self%broker%coo = .true.
call self%broker%init(self%datas)
do k = 1, size(self%strats)
   associate (s => self%strats(k)%s)
      s%id = k
      s%broker => self%broker
      s%datas => self%datas
      s%tradehistoryon = self%tradehistory
      call s%init()
      if (allocated(self%analyzers)) then
         do j = 1, size(self%analyzers)
            call s%add_analyzer(self%analyzers(j)%a, self%analyzers(j)%a%name)
         end do
      end if
      if (allocated(self%sizer)) call s%setsizer(self%sizer)
      call s%run_start()
   end associate
end do
! the timers: the engine's, then the strategies'
allocate (self%run_timers(0))
if (allocated(self%timers)) self%run_timers = self%timers
do k = 1, size(self%strats)
   if (allocated(self%strats(k)%s%timers)) self%run_timers = [self%run_timers, &
      self%strats(k)%s%timers]
end do
do k = 1, size(self%run_timers)
   call self%run_timers(k)%start(self%datas)
end do
do d = 1, nd
   if (.not. allocated(self%datas(d)%calendar) .and. allocated(self%calendar)) &
      self%datas(d)%calendar = self%calendar
end do
! the data feeds sorted by time frame and compression (stable)
order = [(d, d=1, nd)]
do d = 2, nd
   j = d
   do while (j > 1)
      if (key(order(j - 1)) <= key(order(j))) exit
      k = order(j); order(j) = order(j - 1); order(j - 1) = k
      j = j - 1
   end do
end do
if (any(self%datas%resampling) .or. any(self%datas%replaying)) then
   call run_next()
else
   call run_once()
end if
do k = 1, size(self%strats)
   call self%strats(k)%s%run_stop()
end do
deallocate (self%run_timers)
contains
!> a step of the broker and the strategies at date number dt0, for the strategy
!> date stratdt
subroutine step(dt0, stratdt, newbar)
real(kind=dp), intent(in) :: dt0, stratdt
logical, intent(in), optional :: newbar
type(order_t) :: o
integer :: k
self%broker%dtmaster = dt0
call check_timers(dt0, .true.)
if (self%cheat_on_open) then
   do k = 1, size(self%strats)
      call self%strats(k)%s%run_oncepost_open()
   end do
end if
call self%broker%next()
do while (self%broker%get_notification(o))
   call self%strats(o%owner)%s%addnotification(o)
end do
call check_timers(dt0, .false.)
do k = 1, size(self%strats)
   call self%strats(k)%s%run_oncepost(stratdt, newbar)
end do
end subroutine step
!> backtrader's preloaded mode (_runonce): the data feeds advance to the earliest
!> next date
subroutine run_once()
real(kind=dp) :: dt0, dti
integer :: d
do
   dt0 = pos_inf()
   do d = 1, nd
      dt0 = min(dt0, self%datas(order(d))%advance_peek())
   end do
   if (dt0 == pos_inf()) exit
   do d = 1, nd
      dti = self%datas(order(d))%advance_peek()
      self%datas(order(d))%advanced = dti <= dt0
      if (dti <= dt0) self%datas(order(d))%idx = self%datas(order(d))%idx + 1
   end do
   call step(dt0, dt0)
end do
end subroutine run_once
!> backtrader's bar by bar mode (_runnext), which it uses with resampled data: a
!> resampled clone delivers a bar when its source loads the bar closing it (or as
!> soon as the clock passes it, for days and less), the last one at the end
subroutine run_next()
real(kind=dp) :: dt0, dts(nd), stratdt
logical :: ret(nd), any_ret, only_rs, no_rs, last_ret, newbar
integer :: d, i, j, lens(nd), t
type(data_feed) :: saved(nd)
only_rs = all(self%datas%resampling .and. self%datas%rs_parent == 0)
no_rs = .not. any(self%datas%resampling)
do
   ret = .false.
   dts = pos_inf()
   do i = 1, nd
      lens(i) = self%datas(i)%idx
   end do
   do d = 1, nd
      i = order(d)
      associate (f => self%datas(i))
         f%advanced = .false.
         if (f%replaying) then
            ! the next tick: a new bar or the current one updated
            if (f%rp_t >= size(f%rp_bar)) cycle
            saved(i) = f
            f%rp_t = f%rp_t + 1
            t = f%rp_t
            f%idx = f%rp_bar(t)
            f%v_dt(f%idx) = f%rp_dt(t)
            f%v_open(f%idx) = f%rp_o(t)
            f%v_high(f%idx) = f%rp_h(t)
            f%v_low(f%idx) = f%rp_l(t)
            f%v_close(f%idx) = f%rp_c(t)
            f%v_volume(f%idx) = f%rp_v(t)
            f%v_oi(f%idx) = f%rp_oi(t)
            f%has_tick = .true.
            f%tick_open = f%tk_o(t)
            f%tick_high = f%tk_h(t)
            f%tick_low = f%tk_l(t)
            f%tick_close = f%tk_c(t)
            f%advanced = .true.
            ret(i) = .true.
            dts(i) = f%datetime()
            cycle
         end if
         if (f%idx >= f%n()) cycle
         if (f%resampling .and. f%rs_parent > 0) then
            ! a clone: its next bar is delivered when the source loads its trigger
            if (.not. self%datas(f%rs_parent)%advanced) cycle
            if (f%rs_trigger(f%idx + 1) /= self%datas(f%rs_parent)%idx) cycle
         end if
         f%idx = f%idx + 1
         f%advanced = .true.
         ret(i) = .true.
         dts(i) = f%datetime()
      end associate
   end do
   any_ret = any(ret)
   if (any_ret) then
      ! the master's date: the earliest of the feeds that are not resampled
      dt0 = pos_inf()
      do i = 1, nd
         if (.not. ret(i)) cycle
         if (only_rs .or. no_rs .or. .not. self%datas(i)%resampling) dt0 = min(dt0, dts(i))
      end do
      if (dt0 == pos_inf()) dt0 = minval(dts, mask=ret)
      ! resampled feeds that delivered nothing: a bar whose time has come
      do d = 1, nd
         i = order(d)
         associate (f => self%datas(i))
            if (ret(i) .or. .not. f%resampling .or. f%idx >= f%n()) cycle
            if (f%rs_parent > 0 .and. .not. f%rs_forceable) cycle
            if (f%v_dt(f%idx + 1) <= dt0) then
               f%idx = f%idx + 1
               f%advanced = .true.
               ret(i) = .true.
               dts(i) = f%datetime()
            end if
         end associate
      end do
      ! feeds ahead of the master give their bar back
      do i = 1, nd
         if (ret(i) .and. dts(i) > dt0) then
            if (self%datas(i)%replaying) then
               self%datas(i) = saved(i)
            else
               self%datas(i)%idx = self%datas(i)%idx - 1
            end if
            self%datas(i)%advanced = .false.
         end if
      end do
   else
      ! the end: the clones' last bars
      last_ret = .false.
      do d = 1, nd
         i = order(d)
         associate (f => self%datas(i))
            if (f%replaying) cycle
            if (f%resampling .and. f%idx < f%n()) then
               if (f%rs_trigger(f%idx + 1) > self%datas(max(f%rs_parent, 1))%n() .or. &
                  f%rs_parent == 0) then
                  f%idx = f%idx + 1
                  f%advanced = .true.
                  last_ret = .true.
               end if
            end if
         end associate
      end do
      if (.not. last_ret) exit
      dt0 = 0
      do i = 1, nd
         if (self%datas(i)%idx > 0) dt0 = max(dt0, self%datas(i)%datetime())
      end do
   end if
   stratdt = -huge(1.0_dp)
   do i = 1, nd
      if (self%datas(i)%idx > 0) stratdt = max(stratdt, self%datas(i)%datetime())
   end do
   newbar = .false.
   do i = 1, nd
      if (self%datas(i)%idx > lens(i)) newbar = .true.
   end do
   call step(dt0, stratdt, newbar)
end do
end subroutine run_next
subroutine check_timers(dt0, cheat)
real(kind=dp), intent(in) :: dt0
logical, intent(in) :: cheat
integer :: t, j
real(kind=dp) :: when
do t = 1, size(self%run_timers)
   if (self%run_timers(t)%cheat .neqv. cheat) cycle
   if (.not. self%run_timers(t)%check(dt0, self%datas)) cycle
   when = dtime_to_num(self%run_timers(t)%lastwhen)
   if (self%run_timers(t)%owner > 0) call self%strats(self%run_timers(t)%owner)%s%notify_timer( &
      self%run_timers(t)%tid, when)
   if (self%run_timers(t)%strats) then
      do j = 1, size(self%strats)
         call self%strats(j)%s%notify_timer(self%run_timers(t)%tid, when)
      end do
   end if
end do
end subroutine check_timers
integer function key(i)
integer, intent(in) :: i
key = self%datas(i)%timeframe*1000000 + self%datas(i)%compression
end function key
end subroutine cerebro_run

end module bt_cerebro
