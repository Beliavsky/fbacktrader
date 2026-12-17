!> Basics of fbacktrader, a Fortran translation of backtrader
!> (https://github.com/mementum/backtrader, Copyright (C) 2015-2023 Daniel Rodriguez,
!> GPL-3.0): kinds, Python's exactly rounded sum (math.fsum, which backtrader's
!> indicators use), backtrader's dates (float days since 0001-01-01, plus one) and
!> its time frames, and the average and standard deviation of mathsupport.
module bt_base
use, intrinsic :: iso_fortran_env, only: int64, error_unit
use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_positive_inf, &
   ieee_negative_inf, ieee_is_nan, ieee_is_finite
implicit none
private
public :: dp, int64, nan, pos_inf, neg_inf, is_nan, is_finite, bt_error, fsum, average, &
   standarddev, date2num, num2date, time2num, num2time, ordinal, from_ordinal, weekday, &
   isocalendar, days_in_month, dt_date, dt_str, date_str, tf_ticks, tf_microseconds, &
   tf_seconds, tf_minutes, tf_days, tf_weeks, tf_months, tf_years, tf_notimeframe, &
   tf_name, time_max, py_round

integer, parameter :: dp = kind(1.0d0)

!> time frames (backtrader's TimeFrame)
integer, parameter :: tf_ticks = 1, tf_microseconds = 2, tf_seconds = 3, tf_minutes = 4, &
   tf_days = 5, tf_weeks = 6, tf_months = 7, tf_years = 8, tf_notimeframe = 9

contains

real(kind=dp) function nan()
nan = ieee_value(1.0_dp, ieee_quiet_nan)
end function nan

real(kind=dp) function pos_inf()
pos_inf = ieee_value(1.0_dp, ieee_positive_inf)
end function pos_inf

real(kind=dp) function neg_inf()
neg_inf = ieee_value(1.0_dp, ieee_negative_inf)
end function neg_inf

elemental logical function is_nan(x)
real(kind=dp), intent(in) :: x
is_nan = ieee_is_nan(x)
end function is_nan

elemental logical function is_finite(x)
real(kind=dp), intent(in) :: x
is_finite = ieee_is_finite(x)
end function is_finite

subroutine bt_error(msg)
character(len=*), intent(in) :: msg
write (error_unit, '(a)') 'fbacktrader error: '//msg
error stop 1
end subroutine bt_error

function tf_name(tf) result(s)
integer, intent(in) :: tf
character(len=:), allocatable :: s
character(len=12), parameter :: names(9) = [character(len=12) :: 'Ticks', 'MicroSeconds', &
   'Seconds', 'Minutes', 'Days', 'Weeks', 'Months', 'Years', 'NoTimeFrame']
s = trim(names(tf))
end function tf_name

!> the exactly rounded sum of x (Python's math.fsum, Shewchuk's algorithm)
real(kind=dp) function fsum(x) result(hi)
real(kind=dp), intent(in) :: x(:)
real(kind=dp), allocatable :: p(:)
real(kind=dp) :: v, y, t, lo, yr, special
integer :: n, i, j, k
logical :: has_special
allocate (p(max(size(x), 1) + 2))
n = 0
special = 0
has_special = .false.
do k = 1, size(x)
   v = x(k)
   if (.not. ieee_is_finite(v)) then
      if (has_special) then
         special = special + v
      else
         special = v
         has_special = .true.
      end if
      cycle
   end if
   i = 0
   do j = 1, n
      y = p(j)
      if (abs(v) < abs(y)) then
         t = v; v = y; y = t
      end if
      t = v + y
      lo = y - (t - v)
      if (lo /= 0) then
         i = i + 1
         p(i) = lo
      end if
      v = t
   end do
   n = i
   if (v /= 0) then
      n = n + 1
      p(n) = v
   end if
end do
if (has_special) then
   hi = special
   return
end if
hi = 0
lo = 0
if (n > 0) then
   hi = p(n)
   n = n - 1
   do while (n > 0)
      v = hi
      y = p(n)
      n = n - 1
      hi = v + y
      yr = hi - v
      lo = y - yr
      if (lo /= 0) exit
   end do
   if (n > 0) then
      if ((lo < 0 .and. p(n) < 0) .or. (lo > 0 .and. p(n) > 0)) then
         y = lo*2
         v = hi + y
         yr = v - hi
         if (y == yr) hi = v
      end if
   end if
end if
end function fsum

!> backtrader's mathsupport.average: fsum(x)/(len(x) - bessel)
real(kind=dp) function average(x, bessel) result(a)
real(kind=dp), intent(in) :: x(:)
logical, intent(in), optional :: bessel
integer :: b
b = 0
if (present(bessel)) then
   if (bessel) b = 1
end if
a = fsum(x)/(size(x) - b)
end function average

!> backtrader's mathsupport.standarddev: sqrt(average((x - avgx)**2))
real(kind=dp) function standarddev(x, avgx, bessel) result(s)
real(kind=dp), intent(in) :: x(:)
real(kind=dp), intent(in), optional :: avgx
logical, intent(in), optional :: bessel
real(kind=dp) :: m
if (present(avgx)) then
   m = avgx
else
   m = average(x)
end if
s = sqrt(average((x - m)**2, bessel))
end function standarddev

!> Python's round(x, nd): half to even on the decimal value (as repr shows it)
real(kind=dp) function py_round(x, nd) result(r)
real(kind=dp), intent(in) :: x
integer, intent(in) :: nd
character(len=64) :: buf
write (buf, '(f0.' // achar(48 + nd) // ')') x
read (buf, *) r
end function py_round

! ---------------------------------------------------------------- dates

!> the proleptic Gregorian ordinal of a date (date.toordinal: 0001-01-01 is 1)
pure integer function ordinal(y, m, d)
integer, intent(in) :: y, m, d
integer :: yy, era, yoe, doy, doe
yy = y
if (m <= 2) yy = yy - 1
era = merge(yy, yy - 399, yy >= 0)/400
yoe = yy - era*400
doy = (153*(m + merge(-3, 9, m > 2)) + 2)/5 + d - 1
doe = yoe*365 + yoe/4 - yoe/100 + doy
ordinal = era*146097 + doe - 719468 + 719163
end function ordinal

pure subroutine from_ordinal(o, y, m, d)
integer, intent(in) :: o
integer, intent(out) :: y, m, d
integer :: z, era, doe, yoe, doy, mp
z = o - 719163 + 719468
era = merge(z, z - 146096, z >= 0)/146097
doe = z - era*146097
yoe = (doe - doe/1460 + doe/36524 - doe/146096)/365
doy = doe - (365*yoe + yoe/4 - yoe/100)
mp = (5*doy + 2)/153
d = doy - (153*mp + 2)/5 + 1
m = mp + merge(3, -9, mp < 10)
y = yoe + era*400
if (m <= 2) y = y + 1
end subroutine from_ordinal

!> Monday 0 to Sunday 6
pure integer function weekday(o)
integer, intent(in) :: o
weekday = modulo(o + 6, 7)
end function weekday

pure integer function days_in_month(y, m)
integer, intent(in) :: y, m
integer, parameter :: dm(12) = [31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31]
days_in_month = dm(m)
if (m == 2 .and. (mod(y, 4) == 0 .and. (mod(y, 100) /= 0 .or. mod(y, 400) == 0))) &
   days_in_month = 29
end function days_in_month

!> ISO year, week and weekday (1 Monday to 7 Sunday) of an ordinal
pure subroutine isocalendar(o, iy, iw, id)
integer, intent(in) :: o
integer, intent(out) :: iy, iw, id
integer :: y, m, d, wk1
call from_ordinal(o, y, m, d)
id = weekday(o) + 1
iy = y
wk1 = iso_week1(iy)
if (o < wk1) then
   iy = iy - 1
   wk1 = iso_week1(iy)
else if (o >= iso_week1(iy + 1)) then
   iy = iy + 1
   wk1 = iso_week1(iy)
end if
iw = (o - wk1)/7 + 1
contains
pure integer function iso_week1(yr)
integer, intent(in) :: yr
integer :: o4
o4 = ordinal(yr, 1, 4)
iso_week1 = o4 - weekday(o4)
end function iso_week1
end subroutine isocalendar

!> backtrader's date2num: ordinal + fractions of the day (with math.fsum)
real(kind=dp) function date2num(y, m, d, hh, mm, ss, us) result(x)
integer, intent(in) :: y, m, d
integer, intent(in), optional :: hh, mm, ss, us
integer :: h, mi, s, u
h = 0; mi = 0; s = 0; u = 0
if (present(hh)) h = hh
if (present(mm)) mi = mm
if (present(ss)) s = ss
if (present(us)) u = us
x = fsum([real(ordinal(y, m, d), dp), h/24.0_dp, mi/1440.0_dp, s/86400.0_dp, u/86400.0e6_dp])
end function date2num

!> backtrader's time2num: the fraction of a day of a time of day
real(kind=dp) function time2num(hh, mm, ss, us) result(x)
integer, intent(in) :: hh, mm, ss, us
x = ((hh/24.0_dp + mm/1440.0_dp) + ss/86400.0_dp) + us/86400.0e6_dp
end function time2num

!> the time of day of the end of a session by default: 23:59:59.999990
real(kind=dp) function time_max()
time_max = time2num(23, 59, 59, 999990)
end function time_max

!> backtrader's num2date: the date and time of a number (with its corrections
!> for rounding)
subroutine num2date(x, y, m, d, hh, mm, ss, us)
real(kind=dp), intent(in) :: x
integer, intent(out) :: y, m, d, hh, mm, ss, us
integer :: ix
real(kind=dp) :: r, q
ix = int(x)
call from_ordinal(ix, y, m, d)
r = x - ix
q = 24.0_dp*r
hh = int(floor(q)); r = q - floor(q)
q = 60.0_dp*r
mm = int(floor(q)); r = q - floor(q)
q = 60.0_dp*r
ss = int(floor(q)); r = q - floor(q)
us = int(1.0e6_dp*r)
if (us < 10) us = 0
if (us > 999990) then
   ! add 1e6 - us microseconds
   us = 0
   ss = ss + 1
   if (ss == 60) then
      ss = 0
      mm = mm + 1
      if (mm == 60) then
         mm = 0
         hh = hh + 1
         if (hh == 24) then
            hh = 0
            call from_ordinal(ix + 1, y, m, d)
         end if
      end if
   end if
end if
end subroutine num2date

!> the time of day (seconds and microseconds) of a number
subroutine num2time(x, hh, mm, ss, us)
real(kind=dp), intent(in) :: x
integer, intent(out) :: hh, mm, ss, us
integer :: y, m, d
call num2date(x, y, m, d, hh, mm, ss, us)
end subroutine num2time

!> the ordinal of the date of a number
integer function dt_date(x)
real(kind=dp), intent(in) :: x
integer :: y, m, d, hh, mm, ss, us
call num2date(x, y, m, d, hh, mm, ss, us)
dt_date = ordinal(y, m, d)
end function dt_date

!> 'YYYY-MM-DD HH:MM:SS' (with .ffffff if there are microseconds)
function dt_str(x) result(s)
real(kind=dp), intent(in) :: x
character(len=:), allocatable :: s
character(len=32) :: buf
integer :: y, m, d, hh, mm, ss, us
call num2date(x, y, m, d, hh, mm, ss, us)
if (us /= 0) then
   write (buf, '(i4.4,"-",i2.2,"-",i2.2," ",i2.2,":",i2.2,":",i2.2,".",i6.6)') y, m, d, hh, mm, ss, us
else
   write (buf, '(i4.4,"-",i2.2,"-",i2.2," ",i2.2,":",i2.2,":",i2.2)') y, m, d, hh, mm, ss
end if
s = trim(buf)
end function dt_str

function date_str(x) result(s)
real(kind=dp), intent(in) :: x
character(len=10) :: s
integer :: y, m, d, hh, mm, ss, us
call num2date(x, y, m, d, hh, mm, ss, us)
write (s, '(i4.4,"-",i2.2,"-",i2.2)') y, m, d
end function date_str

end module bt_base
