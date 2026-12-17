!> The replay strategies of tools/make_reference.py: indicators rebuilt on each tick
module test_strats3
use backtrader
use test_strats, only: base_rec
implicit none
private
public :: replay_sma, replay_ema

type, extends(base_rec) :: replay_sma
   integer :: sma = 0
   real(kind=dp), allocatable :: seen(:)
contains
   procedure :: init => rs_init
   procedure :: next => rs_next
end type replay_sma

type, extends(base_rec) :: replay_ema
   integer :: ema = 0
   real(kind=dp), allocatable :: seen(:)
contains
   procedure :: init => re_init
   procedure :: next => re_next
end type replay_ema

contains

function sma3(strategy, d) result(l)
class(strategy_t), intent(in) :: strategy
type(data_feed), intent(in) :: d
type(line_t) :: l
l = bt_sma(data_line(d, 'close'), 3)
if (.false.) print *, strategy%id
end function sma3

function ema5(strategy, d) result(l)
class(strategy_t), intent(in) :: strategy
type(data_feed), intent(in) :: d
type(line_t) :: l
l = bt_ema(data_line(d, 'close'), 5)
if (.false.) print *, strategy%id
end function ema5

subroutine rs_init(self)
class(replay_sma), intent(inout) :: self
allocate (self%seen(0))
self%sma = self%add_indicator_fn(sma3)
end subroutine rs_init

subroutine rs_next(self)
class(replay_sma), intent(inout) :: self
self%seen = [self%seen, self%ind(self%sma)]
if (self%position_size() == 0 .and. self%close() > self%ind(self%sma)) then
   call self%buy(size=1.0_dp)
else if (self%position_size() /= 0 .and. self%close() < self%ind(self%sma)) then
   call self%close_position()
end if
end subroutine rs_next

subroutine re_init(self)
class(replay_ema), intent(inout) :: self
allocate (self%seen(0))
self%ema = self%add_indicator_fn(ema5)
end subroutine re_init

subroutine re_next(self)
class(replay_ema), intent(inout) :: self
self%seen = [self%seen, self%ind(self%ema)]
if (self%position_size() == 0 .and. self%close() > self%ind(self%ema)) then
   call self%buy(size=1.0_dp, exectype=o_stop, price=self%close()*1.001_dp)
else if (self%position_size() /= 0 .and. self%close() < self%ind(self%ema)) then
   call self%close_position()
end if
end subroutine re_next

end module test_strats3
