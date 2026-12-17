!> The engine of fbacktrader (backtrader's Cerebro): data feeds, a broker and
!> strategies, run bar by bar as backtrader's default (preloaded) mode runs them:
!> data feeds advance to the earliest next date, the broker executes the pending
!> orders, then each strategy is notified and decides.
module bt_cerebro
use bt_base
use bt_feed
use bt_broker
use bt_strategy
implicit none
private
public :: cerebro_t, strategy_box

type :: strategy_box
   class(strategy_t), allocatable :: s
end type strategy_box

!> the engine (Cerebro)
type :: cerebro_t
   type(data_feed), allocatable :: datas(:)
   type(broker_t) :: broker
   type(strategy_box), allocatable :: strats(:)
   type(analyzer_box), allocatable :: analyzers(:)
   class(sizer_t), allocatable :: sizer
   logical :: cheat_on_open = .false., broker_coo = .true., tradehistory = .false.
contains
   procedure :: adddata => cerebro_adddata
   procedure :: addstrategy => cerebro_addstrategy
   procedure :: addanalyzer => cerebro_addanalyzer
   procedure :: addsizer => cerebro_addsizer
   procedure :: run => cerebro_run
   procedure :: strategy => cerebro_strategy
end type cerebro_t

contains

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
   self%broker%dtmaster = dt0
   if (self%cheat_on_open) then
      do k = 1, size(self%strats)
         call self%strats(k)%s%run_oncepost_open()
      end do
   end if
   ! the broker, then its notifications to the strategies that placed the orders
   call self%broker%next()
   do while (self%broker%get_notification(o))
      call self%strats(o%owner)%s%addnotification(o)
   end do
   do k = 1, size(self%strats)
      call self%strats(k)%s%run_oncepost(dt0)
   end do
end do
do k = 1, size(self%strats)
   call self%strats(k)%s%run_stop()
end do
contains
integer function key(i)
integer, intent(in) :: i
key = self%datas(i)%timeframe*1000000 + self%datas(i)%compression
end function key
end subroutine cerebro_run

end module bt_cerebro
