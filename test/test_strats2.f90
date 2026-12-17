!> The stage 2 strategies of tools/make_reference.py: two time frames, timers and
!> signal strategies
module test_strats2
use backtrader
use test_strats, only: base_rec
implicit none
private
public :: noop_strat, two_frames, timers_strat, sig_strat, sig2_strat

type, extends(base_rec) :: noop_strat
contains
   procedure :: next => noop_next
end type noop_strat

type, extends(base_rec) :: two_frames
   integer :: wsma = 0
contains
   procedure :: init => tf_init
   procedure :: next => tf_next
end type two_frames

type, extends(base_rec) :: timers_strat
   real(kind=dp), allocatable :: tnotes2(:)
contains
   procedure :: init => timers_init
   procedure :: next => timers_next
   procedure :: notify_timer => timers_notify
end type timers_strat

type, extends(signal_strategy) :: sig_strat
   real(kind=dp), allocatable :: onotes(:)
contains
   procedure :: init => sig_init
   procedure :: notify_order => sig_order
end type sig_strat

type, extends(sig_strat) :: sig2_strat
contains
   procedure :: init => sig2_init
end type sig2_strat

contains

subroutine noop_next(self)
class(noop_strat), intent(inout) :: self
if (.false.) print *, self%id
end subroutine noop_next

subroutine tf_init(self)
class(two_frames), intent(inout) :: self
self%wsma = self%add_indicator(bt_sma(data_line(self%datas(2), 'close'), 5), data=2)
end subroutine tf_init

subroutine tf_next(self)
class(two_frames), intent(inout) :: self
if (self%position_size() == 0 .and. self%close(data=1) > self%ind(self%wsma)) then
   call self%buy(size=2.0_dp)
else if (self%position_size() /= 0 .and. self%close(data=1) < self%ind(self%wsma)) then
   call self%close_position()
end if
end subroutine tf_next

subroutine timers_init(self)
class(timers_strat), intent(inout) :: self
integer :: k
allocate (self%tnotes2(0))
k = self%add_timer(when=[10, 30], repeat=30.0_dp, weekdays=[1, 3, 5])
k = self%add_timer(when_kind=session_end, cheat=.true.)
k = self%add_timer(when=[9, 0], offset=20.0_dp, monthdays=[3, 15, 31], monthcarry=.true.)
end subroutine timers_init

subroutine timers_next(self)
class(timers_strat), intent(inout) :: self
if (.false.) print *, self%id
end subroutine timers_next

subroutine timers_notify(self, timer, when)
class(timers_strat), intent(inout) :: self
integer, intent(in) :: timer
real(kind=dp), intent(in) :: when
self%tnotes2 = [self%tnotes2, real(timer, dp), when, real(self%len, dp)]
end subroutine timers_notify

subroutine sig_init(self)
class(sig_strat), intent(inout) :: self
type(line_t) :: c
allocate (self%onotes(0))
c = data_line(self%datas(1), 'close')
call self%signal_add(signal_longshort, sub(c, bt_sma(c, 20)))
end subroutine sig_init

subroutine sig2_init(self)
class(sig2_strat), intent(inout) :: self
type(line_t) :: c
allocate (self%onotes(0))
c = data_line(self%datas(1), 'close')
call self%signal_add(signal_long, sub(c, bt_sma(c, 10)))
call self%signal_add(signal_longexit, bt_crossover(c, bt_sma(c, 30)))
end subroutine sig2_init

subroutine sig_order(self, order)
class(sig_strat), intent(inout) :: self
type(order_t), intent(in) :: order
associate (e => order%executed)
   self%onotes = [self%onotes, real(order%ref, dp), real(order%status, dp), e%size, e%price, &
      e%value, e%comm, e%pnl, e%dt]
end associate
end subroutine sig_order

end module test_strats2
