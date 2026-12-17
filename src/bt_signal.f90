!> Signal strategies (backtrader's SignalStrategy and signal.py): strategies that
!> trade on the sign of signal lines of the signal types. Extend signal_strategy,
!> add signals in init with signal_add, and put any extra logic in next_custom.
module bt_signal
use bt_base
use bt_lines
use bt_broker
use bt_strategy
implicit none
private
public :: signal_strategy, signal_none, signal_longshort, signal_long, signal_long_inv, &
   signal_long_any, signal_short, signal_short_inv, signal_short_any, signal_longexit, &
   signal_longexit_inv, signal_longexit_any, signal_shortexit, signal_shortexit_inv, &
   signal_shortexit_any

integer, parameter :: signal_none = 0, signal_longshort = 1, signal_long = 2, &
   signal_long_inv = 3, signal_long_any = 4, signal_short = 5, signal_short_inv = 6, &
   signal_short_any = 7, signal_longexit = 8, signal_longexit_inv = 9, signal_longexit_any = 10, &
   signal_shortexit = 11, signal_shortexit_inv = 12, signal_shortexit_any = 13

!> a strategy trading on signals: accumulate to add to positions, concurrent to
!> allow orders while one is pending, dtarget the data feed traded
type, abstract, extends(strategy_t) :: signal_strategy
   integer, allocatable :: sigtype(:), sigind(:)
   logical :: accumulate = .false., concurrent = .false.
   integer :: dtarget = 1, sentinel = 0
contains
   procedure :: signal_add => sig_add
   procedure :: next => sig_next
   procedure :: next_custom => sig_noop
   procedure :: before_notify => sig_before_notify
end type signal_strategy

contains

!> add a signal line of a type (signal_long, ...) on data feed data (1)
subroutine sig_add(self, sigtype, line, data)
class(signal_strategy), intent(inout) :: self
integer, intent(in) :: sigtype
type(line_t), intent(in) :: line
integer, intent(in), optional :: data
integer :: k
if (.not. allocated(self%sigtype)) allocate (self%sigtype(0), self%sigind(0))
k = self%add_indicator(line, data)
self%sigtype = [self%sigtype, sigtype]
self%sigind = [self%sigind, k]
end subroutine sig_add

subroutine sig_noop(self)
class(signal_strategy), intent(inout) :: self
if (.false.) print *, self%id
end subroutine sig_noop

!> a completed sentinel order frees the strategy to place another
subroutine sig_before_notify(self)
class(signal_strategy), intent(inout) :: self
integer :: k
if (self%sentinel == 0) return
do k = 1, size(self%orderspending)
   if (self%orderspending(k)%ref == self%sentinel .and. .not. self%orderspending(k)%alive()) then
      self%sentinel = 0
      exit
   end if
end do
end subroutine sig_before_notify

subroutine sig_next(self)
class(signal_strategy), intent(inout) :: self
call next_signal(self)
call self%next_custom()
end subroutine sig_next

!> whether all signals of a type pass a test (true if there is none: Python's
!> all over [[0.0]] gives the test of 0)
logical function all_of(self, t, test) result(r)
class(signal_strategy), intent(in) :: self
integer, intent(in) :: t, test        !< test 1: > 0, -1: < 0, 0: nonzero (truthy)
integer :: k
logical :: any_sig
real(kind=dp) :: x
r = .true.
any_sig = .false.
if (allocated(self%sigtype)) then
   do k = 1, size(self%sigtype)
      if (self%sigtype(k) /= t) cycle
      any_sig = .true.
      x = self%ind(self%sigind(k))
      if (.not. passes(x)) then
         r = .false.
         return
      end if
   end do
end if
if (.not. any_sig) r = passes(0.0_dp)
contains
logical function passes(v)
real(kind=dp), intent(in) :: v
select case (test)
case (1); passes = v > 0
case (-1); passes = v < 0
case default; passes = v /= 0 .or. is_nan(v)
end select
end function passes
end function all_of

logical function has(self, t)
class(signal_strategy), intent(in) :: self
integer, intent(in) :: t
has = .false.
if (allocated(self%sigtype)) has = any(self%sigtype == t)
end function has

subroutine next_signal(self)
class(signal_strategy), intent(inout) :: self
logical :: ls_long, ls_short, l_enter, s_enter, l_exit, s_exit, l_rev, s_rev, l_leave, s_leave
real(kind=dp) :: size
integer :: ref
if (self%sentinel /= 0 .and. .not. self%concurrent) return
ls_long = all_of(self, signal_longshort, 1)
ls_short = all_of(self, signal_longshort, -1)
l_enter = all_of(self, signal_long, 1) .or. all_of(self, signal_long_inv, -1) .or. &
   all_of(self, signal_long_any, 0)
s_enter = all_of(self, signal_short, -1) .or. all_of(self, signal_short_inv, 1) .or. &
   all_of(self, signal_short_any, 0)
l_exit = all_of(self, signal_longexit, -1) .or. all_of(self, signal_longexit_inv, 1) .or. &
   all_of(self, signal_longexit_any, 0)
s_exit = all_of(self, signal_shortexit, 1) .or. all_of(self, signal_shortexit_inv, -1) .or. &
   all_of(self, signal_shortexit_any, 0)
l_rev = .not. has(self, signal_longexit) .and. s_enter
s_rev = .not. has(self, signal_shortexit) .and. l_enter
l_leave = all_of(self, signal_long, -1) .or. all_of(self, signal_long_inv, 1) .or. &
   all_of(self, signal_long_any, 0)
s_leave = all_of(self, signal_short, 1) .or. all_of(self, signal_short_inv, -1) .or. &
   all_of(self, signal_short_any, 0)
l_leave = .not. has(self, signal_longexit) .and. l_leave
s_leave = .not. has(self, signal_shortexit) .and. s_leave
size = self%position_size(self%dtarget)
if (size == 0) then
   if (ls_long .or. l_enter) then
      call self%buy(data=self%dtarget, order=ref)
      self%sentinel = ref
   else if (ls_short .or. s_enter) then
      call self%sell(data=self%dtarget, order=ref)
      self%sentinel = ref
   end if
else if (size > 0) then
   if (ls_short .or. l_exit .or. l_rev .or. l_leave) call self%close_position(data=self%dtarget)
   if (ls_short .or. l_rev) then
      call self%sell(data=self%dtarget, order=ref)
      self%sentinel = ref
   end if
   if (ls_long .or. l_enter) then
      if (self%accumulate) then
         call self%buy(data=self%dtarget, order=ref)
         self%sentinel = ref
      end if
   end if
else
   if (ls_long .or. s_exit .or. s_rev .or. s_leave) call self%close_position(data=self%dtarget)
   if (ls_long .or. s_rev) then
      call self%buy(data=self%dtarget, order=ref)
      self%sentinel = ref
   end if
   if (ls_short .or. s_enter) then
      if (self%accumulate) then
         call self%sell(data=self%dtarget, order=ref)
         self%sentinel = ref
      end if
   end if
end if
end subroutine next_signal

end module bt_signal
