!> Data filters (backtrader's filters and DataFiller/DataFilter feeds), applied as the
!> data are loaded: each takes a data feed and returns the filtered one.
module bt_filters
use bt_base
use bt_feed
implicit none
private
public :: heikin_ashi, renko, session_filter, session_filler, data_filler, calendar_days, &
   day_splitter_close, data_filter, bar_test

abstract interface
   !> whether bar i of data feed d is kept (DataFilter's funcfilter)
   logical function bar_test(d, i)
      import :: data_feed
      type(data_feed), intent(in) :: d
      integer, intent(in) :: i
   end function bar_test
end interface

!> bars being built: appended one by one
type :: bars_t
   real(kind=dp), allocatable :: dt(:), o(:), h(:), l(:), c(:), v(:), oi(:)
   integer :: n = 0
end type bars_t

contains

subroutine bars_init(b, cap)
type(bars_t), intent(out) :: b
integer, intent(in) :: cap
allocate (b%dt(max(cap, 1)), b%o(max(cap, 1)), b%h(max(cap, 1)), b%l(max(cap, 1)), &
   b%c(max(cap, 1)), b%v(max(cap, 1)), b%oi(max(cap, 1)))
b%n = 0
end subroutine bars_init

subroutine bars_add(b, dt, o, h, l, c, v, oi)
type(bars_t), intent(inout) :: b
real(kind=dp), intent(in) :: dt, o, h, l, c, v, oi
real(kind=dp), allocatable :: t(:)
if (b%n == size(b%dt)) then
   call grow(b%dt); call grow(b%o); call grow(b%h); call grow(b%l); call grow(b%c)
   call grow(b%v); call grow(b%oi)
end if
b%n = b%n + 1
b%dt(b%n) = dt; b%o(b%n) = o; b%h(b%n) = h; b%l(b%n) = l; b%c(b%n) = c; b%v(b%n) = v
b%oi(b%n) = oi
contains
subroutine grow(x)
real(kind=dp), allocatable, intent(inout) :: x(:)
allocate (t(2*size(x)))
t(1:size(x)) = x
call move_alloc(t, x)
end subroutine grow
end subroutine bars_add

function bars_feed(src, b) result(r)
type(data_feed), intent(in) :: src
type(bars_t), intent(in) :: b
type(data_feed) :: r
r = src
r%v_dt = b%dt(1:b%n)
r%v_open = b%o(1:b%n)
r%v_high = b%h(1:b%n)
r%v_low = b%l(1:b%n)
r%v_close = b%c(1:b%n)
r%v_volume = b%v(1:b%n)
r%v_oi = b%oi(1:b%n)
r%idx = 0
end function bars_feed

!> the time of day of a date number, in microseconds
integer(int64) function tod(x)
real(kind=dp), intent(in) :: x
tod = dtime_time_us(num_to_dtime(x))
end function tod

integer(int64) function time_us(t)
integer, intent(in) :: t(4)
time_us = ((t(1)*60_int64 + t(2))*60_int64 + t(3))*1000000_int64 + t(4)
end function time_us

!> the step of a feed's bars (seconds, minutes, ...), in microseconds
integer(int64) function tdunit(d, frame)
type(data_feed), intent(in) :: d
logical, intent(in), optional :: frame         !< without the compression
integer(int64) :: u
select case (d%timeframe)
case (tf_minutes); u = 60000000_int64
case (tf_seconds); u = 1000000_int64
case (tf_microseconds); u = 1
case default
   call bt_error('filling needs minutes, seconds or microseconds')
end select
tdunit = u
if (present(frame)) then
   if (frame) return
end if
tdunit = u*d%compression
end function tdunit

!> Heikin-Ashi bars (HeikinAshi)
function heikin_ashi(d) result(r)
type(data_feed), intent(in) :: d
type(data_feed) :: r
real(kind=dp) :: o, h, l, c, hc, ho
integer :: i
r = d
do i = 1, d%n()
   o = d%v_open(i); h = d%v_high(i); l = d%v_low(i); c = d%v_close(i)
   hc = (o + h + l + c)/4.0_dp
   r%v_close(i) = hc
   if (i > 1) then
      ho = (r%v_open(i - 1) + r%v_close(i - 1))/2.0_dp
      r%v_open(i) = ho
      r%v_high(i) = pymax3(ho, hc, h)
      r%v_low(i) = pymin3(ho, hc, l)
   else
      r%v_open(i) = (o + c)/2.0_dp
   end if
end do
contains
real(kind=dp) function pymax3(a, b, c3)
real(kind=dp), intent(in) :: a, b, c3
pymax3 = a
if (b > pymax3) pymax3 = b
if (c3 > pymax3) pymax3 = c3
end function pymax3
real(kind=dp) function pymin3(a, b, c3)
real(kind=dp), intent(in) :: a, b, c3
pymin3 = a
if (b < pymin3) pymin3 = b
if (c3 < pymin3) pymin3 = c3
end function pymin3
end function heikin_ashi

!> Renko bricks (Renko): a brick of size (or open // autosize) when the close (high
!> and low with hilo) moves a brick from the last; bars without a brick are dropped
function renko(d, size, autosize, dynamic, align, roundstart, hilo) result(r)
type(data_feed), intent(in) :: d
real(kind=dp), intent(in), optional :: size, autosize, align
logical, intent(in), optional :: dynamic, roundstart, hilo
type(data_feed) :: r
type(bars_t) :: b
real(kind=dp) :: sz, asz, al, o, top, bot, c, hi, lo, bsize
logical :: dyn, rs, hl, has_size
integer :: i
has_size = present(size)
sz = 0; asz = 20; al = 1; dyn = .false.; rs = .true.; hl = .false.
if (has_size) sz = size
if (present(autosize)) asz = autosize
if (present(align)) al = align
if (present(dynamic)) dyn = dynamic
if (present(roundstart)) rs = roundstart
if (present(hilo)) hl = hilo
call bars_init(b, d%n())
do i = 1, d%n()
   if (i == 1) then
      o = py_round_exact(d%v_open(i)/al, 0)*al
      if (has_size .and. sz /= 0) then
         bsize = sz
      else
         bsize = floor(o/asz)
      end if
      if (rs) o = aint(o)
      top = o + bsize
      bot = o - bsize
   end if
   c = d%v_close(i)
   if (hl) then
      hi = d%v_high(i); lo = d%v_low(i)
   else
      hi = c; lo = c
   end if
   if (hi >= top) then
      bot = top
      if (.not. has_size .and. dyn) then
         bsize = floor(c/asz)
         top = py_round_exact((bot + bsize)/al, 0)*al
      else
         top = bot + bsize
      end if
      call bars_add(b, d%v_dt(i), bot, top, bot, top, 0.0_dp, 0.0_dp)
   else if (lo <= bot) then
      top = bot
      if (.not. has_size .and. dyn) then
         bsize = floor(c/asz)
         bot = py_round_exact((top - bsize)/al, 0)*al
      else
         bot = top - bsize
      end if
      call bars_add(b, d%v_dt(i), top, bot, top, bot, 0.0_dp, 0.0_dp)
   end if
end do
r = bars_feed(d, b)
end function renko

!> the bars within the session, from sessionstart to sessionend (SessionFilter)
function session_filter(d) result(r)
type(data_feed), intent(in) :: d
type(data_feed) :: r
type(bars_t) :: b
integer(int64) :: t, s0, s1
integer :: i
s0 = time_us(d%sessionstart)
s1 = time_us(d%sessionend)
call bars_init(b, d%n())
do i = 1, d%n()
   t = tod(d%v_dt(i))
   if (s0 <= t .and. t <= s1) call bars_add(b, d%v_dt(i), d%v_open(i), d%v_high(i), d%v_low(i), &
      d%v_close(i), d%v_volume(i), d%v_oi(i))
end do
r = bars_feed(d, b)
end function session_filter

!> the missing bars of intraday data filled within the session (DataFiller): at the
!> previous close (or fill_price), with fill_vol and fill_oi (NaN by default)
function data_filler(d, fill_price, fill_vol, fill_oi) result(r)
type(data_feed), intent(in) :: d
real(kind=dp), intent(in), optional :: fill_price, fill_vol, fill_oi
type(data_feed) :: r
type(bars_t) :: b
integer(int64) :: unit, prev, cur, send, sstart
real(kind=dp) :: fv, foi, pclose
integer :: i
fv = nan(); foi = nan()
if (present(fill_vol)) fv = fill_vol
if (present(fill_oi)) foi = fill_oi
unit = tdunit(d)
call bars_init(b, 2*d%n())
do i = 1, d%n()
   if (i > 1) then
      pclose = b%c(b%n)
      prev = num_to_dtime(b%dt(b%n))
      cur = num_to_dtime(d%v_dt(i))
      send = dtime_ordinal(prev)*us_per_day + time_us(d%sessionend)
      if (cur > send) then
         prev = prev + unit
         do while (prev < send)
            call fill(prev)
            prev = prev + unit
         end do
         sstart = dtime_ordinal(cur)*us_per_day + time_us(d%sessionstart)
         do while (sstart < cur)
            call fill(sstart)
            sstart = sstart + unit
         end do
      else
         prev = prev + unit
         do while (prev < cur)
            call fill(prev)
            prev = prev + unit
         end do
      end if
   end if
   call bars_add(b, d%v_dt(i), d%v_open(i), d%v_high(i), d%v_low(i), d%v_close(i), &
      d%v_volume(i), d%v_oi(i))
end do
r = bars_feed(d, b)
contains
subroutine fill(t)
integer(int64), intent(in) :: t
real(kind=dp) :: p
p = pclose
if (present(fill_price)) then
   if (fill_price /= 0) p = fill_price
end if
call bars_add(b, dtime_to_num(t), p, p, p, p, fv, foi)
end subroutine fill
end function data_filler

!> the missing bars within each session filled (SessionFiller): at the previous
!> close (or fill_price); skip_first_fill skips the session's first gap at the start
function session_filler(d, fill_price, fill_vol, fill_oi, skip_first_fill) result(r)
type(data_feed), intent(in) :: d
real(kind=dp), intent(in), optional :: fill_price, fill_vol, fill_oi
logical, intent(in), optional :: skip_first_fill
type(data_feed) :: r
type(bars_t) :: b
integer(int64) :: tdframe, unit, cur, sessend, sessstart, prev
integer(int64), parameter :: maxdate = huge(1_int64)
real(kind=dp) :: fv, foi
logical :: seenbar, skip
integer :: i
fv = nan(); foi = nan(); skip = .true.
if (present(fill_vol)) fv = fill_vol
if (present(fill_oi)) foi = fill_oi
if (present(skip_first_fill)) skip = skip_first_fill
tdframe = tdunit(d, frame=.true.)
unit = tdunit(d)
seenbar = .false.
sessend = maxdate
prev = 0
call bars_init(b, 2*d%n())
do i = 1, d%n()
   cur = num_to_dtime(d%v_dt(i))
   if (cur > sessend) then
      call fillbars(prev, sessend + tdframe)
      sessend = maxdate
   end if
   if (sessend == maxdate) then
      sessstart = dtime_ordinal(cur)*us_per_day + time_us(d%sessionstart)
      sessend = dtime_ordinal(cur)*us_per_day + time_us(d%sessionend)
      if (sessstart <= cur .and. cur <= sessend) then
         if (seenbar .or. .not. skip) call fillbars(sessstart - unit, cur)
      end if
      seenbar = .true.
   else
      call fillbars(prev, cur)
   end if
   prev = cur
   call bars_add(b, d%v_dt(i), d%v_open(i), d%v_high(i), d%v_low(i), d%v_close(i), &
      d%v_volume(i), d%v_oi(i))
end do
r = bars_feed(d, b)
contains
subroutine fillbars(t0, t1)
integer(int64), intent(in) :: t0, t1
integer(int64) :: t
real(kind=dp) :: p
t = t0 + unit
do while (t < t1)
   p = b%c(max(b%n, 1))
   if (present(fill_price)) then
      if (fill_price /= 0) p = fill_price
   end if
   call bars_add(b, dtime_to_num(t), p, p, p, p, fv, foi)
   t = t + unit
end do
end subroutine fillbars
end function session_filler

!> the missing calendar days of daily data filled (CalendarDays): at fill_price if
!> positive, the previous close if 0, the previous high-low midpoint if -1
function calendar_days(d, fill_price, fill_vol, fill_oi) result(r)
type(data_feed), intent(in) :: d
real(kind=dp), intent(in) :: fill_price
real(kind=dp), intent(in), optional :: fill_vol, fill_oi
type(data_feed) :: r
type(bars_t) :: b
real(kind=dp) :: fv, foi, p
integer(int64) :: t, tm
integer :: i, dt, lastdt
fv = nan(); foi = nan()
if (present(fill_vol)) fv = fill_vol
if (present(fill_oi)) foi = fill_oi
call bars_init(b, 2*d%n())
lastdt = huge(1)
do i = 1, d%n()
   t = num_to_dtime(d%v_dt(i))
   dt = dtime_ordinal(t)
   tm = dtime_time_us(t)
   if (i > 1 .and. dt - lastdt > 1) then
      if (fill_price > 0) then
         p = fill_price
      else if (fill_price == 0) then
         p = d%v_close(i - 1)
      else
         p = (d%v_high(i - 1) + d%v_low(i - 1))/2.0_dp
      end if
      do while (lastdt < dt)
         lastdt = lastdt + 1
         call bars_add(b, dtime_to_num(lastdt*us_per_day + tm), p, p, p, p, fv, foi)
      end do
      ! the last fill is the current day: backtrader adds it, then the bar itself
   end if
   lastdt = dt
   call bars_add(b, d%v_dt(i), d%v_open(i), d%v_high(i), d%v_low(i), d%v_close(i), &
      d%v_volume(i), d%v_oi(i))
end do
r = bars_feed(d, b)
end function calendar_days

!> each daily bar split into an open-high-low bar at the session's start (its close
!> the mean of open, high and low) and a close bar at its end (DaySplitter_Close)
function day_splitter_close(d, closevol) result(r)
type(data_feed), intent(in) :: d
real(kind=dp), intent(in), optional :: closevol
type(data_feed) :: r
type(bars_t) :: b
real(kind=dp) :: cv, vohl
integer :: i, o
cv = 0.5_dp
if (present(closevol)) cv = closevol
call bars_init(b, 2*d%n())
do i = 1, d%n()
   o = dt_date(d%v_dt(i))
   vohl = aint(d%v_volume(i)*(1.0_dp - cv))
   call bars_add(b, dtime_to_num(o*us_per_day + time_us(d%sessionstart)), d%v_open(i), &
      d%v_high(i), d%v_low(i), (d%v_open(i) + d%v_high(i) + d%v_low(i))/3.0_dp, vohl, d%v_oi(i))
   call bars_add(b, dtime_to_num(o*us_per_day + time_us(d%sessionend)), d%v_close(i), &
      d%v_close(i), d%v_close(i), d%v_close(i), d%v_volume(i) - vohl, d%v_oi(i))
end do
r = bars_feed(d, b)
end function day_splitter_close

!> the bars for which test is true (DataFilter)
function data_filter(d, test) result(r)
type(data_feed), intent(in) :: d
procedure(bar_test) :: test
type(data_feed) :: r
type(bars_t) :: b
integer :: i
call bars_init(b, d%n())
do i = 1, d%n()
   if (test(d, i)) call bars_add(b, d%v_dt(i), d%v_open(i), d%v_high(i), d%v_low(i), &
      d%v_close(i), d%v_volume(i), d%v_oi(i))
end do
r = bars_feed(d, b)
end function data_filter

end module bt_filters
