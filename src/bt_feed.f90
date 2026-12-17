!> Data feeds (backtrader's feed and feeds): bars of open, high, low, close, volume
!> and open interest with their date numbers, loaded in full (backtrader's preload),
!> from backtrader's CSV format, Yahoo's, a generic CSV or arrays.
module bt_feed
use bt_base
implicit none
private
public :: data_feed, read_btcsv, read_yahoo_csv, read_generic_csv, make_data, py_round_exact, &
   trading_calendar, dtime_of, dtime_to_num, num_to_dtime, dtime_ordinal, dtime_time_us, &
   us_per_day

integer(int64), parameter :: us_per_day = 86400000000_int64

!> a trading calendar (TradingCalendar): the session's open and close times, holidays
!> (ordinals), early days with their own times, and days off (ISO weekdays)
type :: trading_calendar
   integer :: open(4) = [0, 0, 0, 0]
   integer :: close(4) = [23, 59, 59, 999990]
   integer, allocatable :: holidays(:)
   integer, allocatable :: early(:), early_open(:, :), early_close(:, :)
   integer, allocatable :: offdays(:)
contains
   procedure :: nextday => cal_nextday
   procedure :: schedule => cal_schedule
   procedure :: last_weekday => cal_last_weekday
   procedure :: last_monthday => cal_last_monthday
   procedure :: last_yearday => cal_last_yearday
end type trading_calendar

!> a data feed: the bars (from 1) and the number of bars seen so far (len(data))
type :: data_feed
   character(len=:), allocatable :: name
   integer :: timeframe = tf_days, compression = 1
   integer :: sessionstart(4) = [0, 0, 0, 0]           !< hour, minute, second, microsecond
   integer :: sessionend(4) = [23, 59, 59, 999990]
   real(kind=dp), allocatable :: v_dt(:), v_open(:), v_high(:), v_low(:), v_close(:), &
      v_volume(:), v_oi(:)
   integer :: idx = 0                                   !< bars delivered: len(data)
   integer :: minperiod = 1
   logical :: advanced = .false.                        !< advanced in the current step
   type(trading_calendar), allocatable :: calendar
   ! resampled data: the source bar whose loading delivers each bar (n + 1 for the
   ! last, delivered at the end), the source feed in the run (0 if none) and whether
   ! a bar can be delivered as soon as the clock passes its time (days and less)
   logical :: resampling = .false., rs_forceable = .false.
   integer, allocatable :: rs_trigger(:), rs_member(:)
   integer :: rs_parent = 0
   ! replayed data: for each tick (source bar) its bar and the bar so far, and the
   ! tick's own prices (which the broker fills at)
   logical :: replaying = .false., has_tick = .false.
   integer, allocatable :: rp_bar(:)
   real(kind=dp), allocatable :: rp_dt(:), rp_o(:), rp_h(:), rp_l(:), rp_c(:), rp_v(:), &
      rp_oi(:), tk_o(:), tk_h(:), tk_l(:), tk_c(:)
   integer :: rp_t = 0
   real(kind=dp) :: tick_open = 0, tick_high = 0, tick_low = 0, tick_close = 0
contains
   procedure :: n => feed_n
   procedure :: len => feed_len
   procedure :: datetime => feed_datetime
   procedure :: open => feed_open
   procedure :: high => feed_high
   procedure :: low => feed_low
   procedure :: close => feed_close
   procedure :: volume => feed_volume
   procedure :: oi => feed_oi
   procedure :: advance_peek => feed_advance_peek
   procedure :: eos => feed_eos
   procedure :: session_end_num => feed_session_end_num
   procedure :: getnexteos => feed_getnexteos
   procedure :: slice_to => feed_slice_to
end type data_feed

contains

! ---------------------------------------------------------------- datetimes

!> a datetime as microseconds since the start of ordinal 0 (as Python's datetime)
pure integer(int64) function dtime_of(o, hh, mm, ss, us)
integer, intent(in) :: o, hh, mm, ss, us
dtime_of = o*us_per_day + ((hh*60_int64 + mm)*60_int64 + ss)*1000000_int64 + us
end function dtime_of

pure integer function dtime_ordinal(t)
integer(int64), intent(in) :: t
dtime_ordinal = int(t/us_per_day)
end function dtime_ordinal

pure integer(int64) function dtime_time_us(t)
integer(int64), intent(in) :: t
dtime_time_us = mod(t, us_per_day)
end function dtime_time_us

!> the date number of a datetime (date2num)
real(kind=dp) function dtime_to_num(t) result(x)
integer(int64), intent(in) :: t
integer :: y, m, d
integer(int64) :: r
call from_ordinal(dtime_ordinal(t), y, m, d)
r = dtime_time_us(t)
x = date2num(y, m, d, int(r/3600000000_int64), int(mod(r, 3600000000_int64)/60000000_int64), &
   int(mod(r, 60000000_int64)/1000000_int64), int(mod(r, 1000000_int64)))
end function dtime_to_num

!> the datetime of a date number (num2date)
integer(int64) function num_to_dtime(x) result(t)
real(kind=dp), intent(in) :: x
integer :: y, m, d, hh, mm, ss, us
call num2date(x, y, m, d, hh, mm, ss, us)
t = dtime_of(ordinal(y, m, d), hh, mm, ss, us)
end function num_to_dtime

! ---------------------------------------------------------------- calendar

logical function cal_off(self, o)
class(trading_calendar), intent(in) :: self
integer, intent(in) :: o
integer, allocatable :: off(:)
if (allocated(self%offdays)) then
   off = self%offdays
else
   off = [6, 7]
end if
cal_off = any(off == weekday(o) + 1)
if (allocated(self%holidays)) cal_off = cal_off .or. any(self%holidays == o)
end function cal_off

!> the next trading day after day o (an ordinal)
integer function cal_nextday(self, o) result(n)
class(trading_calendar), intent(in) :: self
integer, intent(in) :: o
n = o
do
   n = n + 1
   if (.not. cal_off(self, n)) exit
end do
end function cal_nextday

!> the opening and closing datetimes of the session at or after datetime t
subroutine cal_schedule(self, t, opening, closing)
class(trading_calendar), intent(in) :: self
integer(int64), intent(in) :: t
integer(int64), intent(out) :: opening, closing
integer(int64) :: day
integer :: o, k, op(4), cl(4)
day = t
do
   o = dtime_ordinal(day)
   op = self%open
   cl = self%close
   if (allocated(self%early)) then
      k = findloc(self%early, o, dim=1)
      if (k > 0) then
         op = self%early_open(:, k)
         cl = self%early_close(:, k)
      end if
   end if
   closing = dtime_of(o, cl(1), cl(2), cl(3), cl(4))
   if (day > closing) then
      day = day + us_per_day
      cycle
   end if
   opening = dtime_of(o, op(1), op(2), op(3), op(4))
   exit
end do
end subroutine cal_schedule

logical function cal_last_weekday(self, o)
class(trading_calendar), intent(in) :: self
integer, intent(in) :: o
integer :: iy, iw, id, iy2, iw2, id2
call isocalendar(o, iy, iw, id)
call isocalendar(self%nextday(o), iy2, iw2, id2)
cal_last_weekday = iw /= iw2
end function cal_last_weekday

logical function cal_last_monthday(self, o)
class(trading_calendar), intent(in) :: self
integer, intent(in) :: o
integer :: y, m, d, y2, m2, d2
call from_ordinal(o, y, m, d)
call from_ordinal(self%nextday(o), y2, m2, d2)
cal_last_monthday = m /= m2
end function cal_last_monthday

logical function cal_last_yearday(self, o)
class(trading_calendar), intent(in) :: self
integer, intent(in) :: o
integer :: y, m, d, y2, m2, d2
call from_ordinal(o, y, m, d)
call from_ordinal(self%nextday(o), y2, m2, d2)
cal_last_yearday = y /= y2
end function cal_last_yearday

!> the first n bars (for rebuilding indicators of replayed data)
function feed_slice_to(self, n) result(d)
class(data_feed), intent(in) :: self
integer, intent(in) :: n
type(data_feed) :: d
d%name = self%name
d%timeframe = self%timeframe
d%compression = self%compression
d%sessionstart = self%sessionstart
d%sessionend = self%sessionend
d%v_dt = self%v_dt(1:n)
d%v_open = self%v_open(1:n)
d%v_high = self%v_high(1:n)
d%v_low = self%v_low(1:n)
d%v_close = self%v_close(1:n)
d%v_volume = self%v_volume(1:n)
d%v_oi = self%v_oi(1:n)
d%idx = n
end function feed_slice_to

!> the end of the session of the current bar (_getnexteos): the datetime and its
!> date number
subroutine feed_getnexteos(self, nexteos, nextdteos)
class(data_feed), intent(in) :: self
integer(int64), intent(out) :: nexteos
real(kind=dp), intent(out) :: nextdteos
integer(int64) :: dtime, opening
dtime = num_to_dtime(self%datetime())
if (.not. allocated(self%calendar)) then
   nexteos = dtime_of(dtime_ordinal(dtime), self%sessionend(1), self%sessionend(2), &
      self%sessionend(3), self%sessionend(4))
   nextdteos = dtime_to_num(nexteos)
   nexteos = num_to_dtime(nextdteos)
   do while (dtime > nexteos)
      nexteos = nexteos + us_per_day
   end do
else
   call self%calendar%schedule(dtime, opening, nexteos)
end if
nextdteos = dtime_to_num(nexteos)
end subroutine feed_getnexteos

integer function feed_n(self)
class(data_feed), intent(in) :: self
feed_n = 0
if (allocated(self%v_close)) feed_n = size(self%v_close)
end function feed_n

integer function feed_len(self)
class(data_feed), intent(in) :: self
feed_len = self%idx
end function feed_len

!> the value ago bars before the current one (ago 0 the current, -1 the previous,
!> as data.close[-1]); NaN outside the bars seen
real(kind=dp) function at(v, idx, ago)
real(kind=dp), intent(in) :: v(:)
integer, intent(in) :: idx
integer, intent(in), optional :: ago
integer :: k
k = idx
if (present(ago)) k = idx + ago
if (k < 1 .or. k > size(v)) then
   at = nan()
else
   at = v(k)
end if
end function at

real(kind=dp) function feed_datetime(self, ago)
class(data_feed), intent(in) :: self
integer, intent(in), optional :: ago
feed_datetime = at(self%v_dt, self%idx, ago)
end function feed_datetime

real(kind=dp) function feed_open(self, ago)
class(data_feed), intent(in) :: self
integer, intent(in), optional :: ago
feed_open = at(self%v_open, self%idx, ago)
end function feed_open

real(kind=dp) function feed_high(self, ago)
class(data_feed), intent(in) :: self
integer, intent(in), optional :: ago
feed_high = at(self%v_high, self%idx, ago)
end function feed_high

real(kind=dp) function feed_low(self, ago)
class(data_feed), intent(in) :: self
integer, intent(in), optional :: ago
feed_low = at(self%v_low, self%idx, ago)
end function feed_low

real(kind=dp) function feed_close(self, ago)
class(data_feed), intent(in) :: self
integer, intent(in), optional :: ago
feed_close = at(self%v_close, self%idx, ago)
end function feed_close

real(kind=dp) function feed_volume(self, ago)
class(data_feed), intent(in) :: self
integer, intent(in), optional :: ago
feed_volume = at(self%v_volume, self%idx, ago)
end function feed_volume

real(kind=dp) function feed_oi(self, ago)
class(data_feed), intent(in) :: self
integer, intent(in), optional :: ago
feed_oi = at(self%v_oi, self%idx, ago)
end function feed_oi

!> the date number of the next bar (infinity if none)
real(kind=dp) function feed_advance_peek(self)
class(data_feed), intent(in) :: self
if (self%idx < self%n()) then
   feed_advance_peek = self%v_dt(self%idx + 1)
else
   feed_advance_peek = pos_inf()
end if
end function feed_advance_peek

!> the end of the session of the current bar's day, or of the next day if it is
!> already past (an order's dteos)
real(kind=dp) function feed_eos(self) result(e)
class(data_feed), intent(in) :: self
real(kind=dp) :: dt
integer :: y, m, d, hh, mm, ss, us
dt = self%datetime()
call num2date(dt, y, m, d, hh, mm, ss, us)
e = date2num(y, m, d, self%sessionend(1), self%sessionend(2), self%sessionend(3), &
   self%sessionend(4))
if (e < dt) then
   call from_ordinal(ordinal(y, m, d) + 1, y, m, d)
   e = date2num(y, m, d, self%sessionend(1), self%sessionend(2), self%sessionend(3), &
      self%sessionend(4))
end if
end function feed_eos

!> the date number of a date at the end of the session
real(kind=dp) function feed_session_end_num(self, y, m, d)
class(data_feed), intent(in) :: self
integer, intent(in) :: y, m, d
feed_session_end_num = date2num(y, m, d, self%sessionend(1), self%sessionend(2), &
   self%sessionend(3), self%sessionend(4))
end function feed_session_end_num

! ---------------------------------------------------------------- readers

!> Python's round(x, nd): half to even on the exact decimal value of x
real(kind=dp) function py_round_exact(x, nd) result(r)
real(kind=dp), intent(in) :: x
integer, intent(in) :: nd
character(len=400) :: buf
character(len=:), allocatable :: s, ip, fp, rest
integer :: k, i, carry, dig
logical :: up, neg
character(len=:), allocatable :: digits
if (.not. is_finite(x)) then
   r = x
   return
end if
write (buf, '(f0.80)') abs(x)
s = trim(adjustl(buf))
if (s(1:1) == '.') s = '0'//s
neg = x < 0
k = index(s, '.')
ip = s(:k - 1)
fp = s(k + 1:)
rest = fp(nd + 1:)
fp = fp(:nd)
! decide on the rest
up = .false.
if (len(rest) > 0) then
   if (rest(1:1) > '5') then
      up = .true.
   else if (rest(1:1) == '5') then
      if (verify(rest(2:), '0') /= 0) then
         up = .true.
      else
         ! a tie: to even
         if (nd > 0) then
            dig = iachar(fp(nd:nd)) - 48
         else
            dig = iachar(ip(len(ip):len(ip))) - 48
         end if
         up = mod(dig, 2) == 1
      end if
   end if
end if
digits = ip//fp
if (up) then
   carry = 1
   do i = len(digits), 1, -1
      dig = iachar(digits(i:i)) - 48 + carry
      carry = dig/10
      digits(i:i) = achar(48 + mod(dig, 10))
      if (carry == 0) exit
   end do
   if (carry > 0) digits = '1'//digits
end if
s = digits(:len(digits) - nd)//'.'//digits(len(digits) - nd + 1:)
if (nd == 0) s = digits//'.0'
read (s, *) r
if (neg) r = -r
end function py_round_exact

subroutine split_line(line, sep, fields)
character(len=*), intent(in) :: line
character, intent(in) :: sep
character(len=64), allocatable, intent(out) :: fields(:)
integer :: p, q
character(len=:), allocatable :: t
t = trim(line)
if (len(t) > 0) then
   if (t(len(t):len(t)) == achar(13)) t = t(:len(t) - 1)
end if
allocate (fields(0))
p = 1
do
   q = index(t(p:), sep)
   if (q == 0) then
      fields = [character(len=64) :: fields, t(p:)]
      exit
   end if
   fields = [character(len=64) :: fields, t(p:p + q - 2)]
   p = p + q
end do
end subroutine split_line

subroutine read_lines(path, lines, nlines)
character(len=*), intent(in) :: path
character(len=512), allocatable, intent(out) :: lines(:)
integer, intent(out) :: nlines
integer :: u, ios
character(len=512) :: buf
open (newunit=u, file=path, status='old', action='read', iostat=ios)
if (ios /= 0) call bt_error('cannot open '//path)
nlines = 0
do
   read (u, '(a)', iostat=ios) buf
   if (ios /= 0) exit
   nlines = nlines + 1
end do
rewind (u)
allocate (lines(nlines))
do ios = 1, nlines
   read (u, '(a)') lines(ios)
end do
close (u)
end subroutine read_lines

!> keep the bars from fromdate to todate (date numbers)
subroutine finish_feed(d, dt, o, h, l, c, v, oi, n, fromdate, todate)
type(data_feed), intent(inout) :: d
real(kind=dp), intent(in) :: dt(:), o(:), h(:), l(:), c(:), v(:), oi(:)
integer, intent(in) :: n
real(kind=dp), intent(in), optional :: fromdate, todate
logical, allocatable :: keep(:)
integer :: k, last
allocate (keep(n))
keep = .true.
last = n
if (present(fromdate)) keep = keep .and. dt(1:n) >= fromdate
if (present(todate)) then
   do k = 1, n
      if (dt(k) > todate) then
         last = k - 1
         exit
      end if
   end do
   keep(last + 1:) = .false.
end if
d%v_dt = pack(dt(1:n), keep)
d%v_open = pack(o(1:n), keep)
d%v_high = pack(h(1:n), keep)
d%v_low = pack(l(1:n), keep)
d%v_close = pack(c(1:n), keep)
d%v_volume = pack(v(1:n), keep)
d%v_oi = pack(oi(1:n), keep)
d%idx = 0
end subroutine finish_feed

subroutine set_common(d, path, name, timeframe, compression, sessionend)
type(data_feed), intent(inout) :: d
character(len=*), intent(in) :: path
character(len=*), intent(in), optional :: name
integer, intent(in), optional :: timeframe, compression, sessionend(4)
d%name = path
if (present(name)) d%name = name
if (present(timeframe)) d%timeframe = timeframe
if (present(compression)) d%compression = compression
if (present(sessionend)) d%sessionend = sessionend
end subroutine set_common

!> backtrader's own CSV format (BacktraderCSVData): Date[,Time],Open,High,Low,Close,
!> Volume,OpenInterest with a header line; daily bars end at sessionend
function read_btcsv(path, name, fromdate, todate, timeframe, compression, sessionend) result(d)
character(len=*), intent(in) :: path
character(len=*), intent(in), optional :: name
real(kind=dp), intent(in), optional :: fromdate, todate
integer, intent(in), optional :: timeframe, compression, sessionend(4)
type(data_feed) :: d
character(len=512), allocatable :: lines(:)
character(len=64), allocatable :: f(:)
real(kind=dp), allocatable :: dt(:), o(:), h(:), l(:), c(:), v(:), oi(:)
integer :: nl, k, n, y, m, dd, hh, mi, ss, j
call set_common(d, path, name, timeframe, compression, sessionend)
call read_lines(path, lines, nl)
allocate (dt(nl), o(nl), h(nl), l(nl), c(nl), v(nl), oi(nl))
n = 0
do k = 2, nl
   if (len_trim(lines(k)) == 0) cycle
   call split_line(lines(k), ',', f)
   n = n + 1
   read (f(1)(1:4), *) y
   read (f(1)(6:7), *) m
   read (f(1)(9:10), *) dd
   j = 2
   if (size(f) == 8) then
      read (f(2)(1:2), *) hh
      read (f(2)(4:5), *) mi
      read (f(2)(7:8), *) ss
      dt(n) = date2num(y, m, dd, hh, mi, ss, 0)
      j = 3
   else
      dt(n) = date2num(y, m, dd, d%sessionend(1), d%sessionend(2), d%sessionend(3), d%sessionend(4))
   end if
   read (f(j), *) o(n)
   read (f(j + 1), *) h(n)
   read (f(j + 2), *) l(n)
   read (f(j + 3), *) c(n)
   read (f(j + 4), *) v(n)
   read (f(j + 5), *) oi(n)
end do
call finish_feed(d, dt, o, h, l, c, v, oi, n, fromdate, todate)
end function read_btcsv

!> Yahoo's CSV (YahooFinanceCSVData): Date,Open,High,Low,Close,Adj Close,Volume;
!> prices adjusted by the adjusted close and rounded to decimals (2) by default,
!> lines with 'null' skipped; reverse for files in descending order
function read_yahoo_csv(path, name, fromdate, todate, adjclose, adjvolume, round, decimals, &
   reverse, swapcloses) result(d)
character(len=*), intent(in) :: path
character(len=*), intent(in), optional :: name
real(kind=dp), intent(in), optional :: fromdate, todate
logical, intent(in), optional :: adjclose, adjvolume, round, reverse, swapcloses
integer, intent(in), optional :: decimals
type(data_feed) :: d
character(len=512), allocatable :: lines(:)
character(len=64), allocatable :: f(:)
real(kind=dp), allocatable :: dt(:), o(:), h(:), l(:), c(:), v(:), oi(:)
real(kind=dp) :: adj, factor, t
integer :: nl, k, n, y, m, dd, nd, ios
logical :: do_adj, do_adjv, do_round, rev, swap
do_adj = .true.; do_adjv = .true.; do_round = .true.; rev = .false.; swap = .false.; nd = 2
if (present(adjclose)) do_adj = adjclose
if (present(adjvolume)) do_adjv = adjvolume
if (present(round)) do_round = round
if (present(reverse)) rev = reverse
if (present(swapcloses)) swap = swapcloses
if (present(decimals)) nd = decimals
call set_common(d, path, name)
call read_lines(path, lines, nl)
if (rev) lines(2:nl) = lines(nl:2:-1)
allocate (dt(nl), o(nl), h(nl), l(nl), c(nl), v(nl), oi(nl))
n = 0
do k = 2, nl
   if (len_trim(lines(k)) == 0) cycle
   if (index(lines(k), 'null') > 0) cycle
   call split_line(lines(k), ',', f)
   n = n + 1
   read (f(1)(1:4), *) y
   read (f(1)(6:7), *) m
   read (f(1)(9:10), *) dd
   dt(n) = date2num(y, m, dd, d%sessionend(1), d%sessionend(2), d%sessionend(3), d%sessionend(4))
   read (f(2), *) o(n)
   read (f(3), *) h(n)
   read (f(4), *) l(n)
   read (f(5), *) c(n)
   read (f(6), *) adj
   read (f(7), *, iostat=ios) v(n)
   if (ios /= 0) v(n) = 0
   oi(n) = 0
   if (swap) then
      t = c(n); c(n) = adj; adj = t
   end if
   factor = c(n)/adj
   if (do_adj) then
      o(n) = o(n)/factor
      h(n) = h(n)/factor
      l(n) = l(n)/factor
      c(n) = adj
      if (do_adjv) v(n) = v(n)*factor
   end if
   if (do_round) then
      o(n) = py_round_exact(o(n), nd)
      h(n) = py_round_exact(h(n), nd)
      l(n) = py_round_exact(l(n), nd)
      c(n) = py_round_exact(c(n), nd)
   end if
   v(n) = py_round_exact(v(n), 0)
end do
call finish_feed(d, dt, o, h, l, c, v, oi, n, fromdate, todate)
end function read_yahoo_csv

!> a generic CSV (GenericCSVData): columns (from 0, -1 for none) of the date, time,
!> prices, volume and open interest; dtformat and tmformat in strptime's %Y %m %d
!> %H %M %S; empty fields are nullvalue
function read_generic_csv(path, name, dtformat, tmformat, datetime, time, open, high, low, &
   close, volume, openinterest, nullvalue, separator, headers, timeframe, compression, &
   fromdate, todate, sessionend) result(d)
character(len=*), intent(in) :: path
character(len=*), intent(in), optional :: name, dtformat, tmformat
integer, intent(in), optional :: datetime, time, open, high, low, close, volume, openinterest
real(kind=dp), intent(in), optional :: nullvalue, fromdate, todate
character, intent(in), optional :: separator
logical, intent(in), optional :: headers
integer, intent(in), optional :: timeframe, compression, sessionend(4)
type(data_feed) :: d
character(len=512), allocatable :: lines(:)
character(len=64), allocatable :: f(:)
real(kind=dp), allocatable :: dt(:), vals(:, :)
character(len=:), allocatable :: dfmt, tfmt
integer :: col(7), cdt, ctm, nl, k, n, j, first, t(7)
real(kind=dp) :: nullv, dtnum, eos
character :: sep
dfmt = '%Y-%m-%d %H:%M:%S'
if (present(dtformat)) dfmt = dtformat
tfmt = '%H:%M:%S'
if (present(tmformat)) tfmt = tmformat
cdt = 0; ctm = -1
if (present(datetime)) cdt = datetime
if (present(time)) ctm = time
col = [1, 2, 3, 4, 5, 6, -1]
if (present(open)) col(1) = open
if (present(high)) col(2) = high
if (present(low)) col(3) = low
if (present(close)) col(4) = close
if (present(volume)) col(5) = volume
col(6) = 6
if (present(openinterest)) col(6) = openinterest
nullv = nan()
if (present(nullvalue)) nullv = nullvalue
sep = ','
if (present(separator)) sep = separator
first = 2
if (present(headers)) then
   if (.not. headers) first = 1
end if
call set_common(d, path, name, timeframe, compression, sessionend)
call read_lines(path, lines, nl)
allocate (dt(nl), vals(nl, 6))
n = 0
do k = first, nl
   if (len_trim(lines(k)) == 0) cycle
   call split_line(lines(k), sep, f)
   n = n + 1
   t = 0
   call parse_fmt(trim(f(cdt + 1)), dfmt, t)
   if (ctm >= 0) call parse_fmt(trim(f(ctm + 1)), tfmt, t)
   dtnum = date2num(t(1), t(2), t(3), t(4), t(5), t(6), 0)
   if (d%timeframe >= tf_days) then
      eos = date2num(t(1), t(2), t(3), d%sessionend(1), d%sessionend(2), d%sessionend(3), &
         d%sessionend(4))
      dt(n) = merge(eos, dtnum, eos > dtnum)
   else
      dt(n) = dtnum
   end if
   do j = 1, 6
      if (col(j) < 0) then
         vals(n, j) = nullv
      else if (len_trim(f(col(j) + 1)) == 0) then
         vals(n, j) = nullv
      else
         read (f(col(j) + 1), *) vals(n, j)
      end if
   end do
end do
call finish_feed(d, dt, vals(:, 1), vals(:, 2), vals(:, 3), vals(:, 4), vals(:, 5), vals(:, 6), &
   n, fromdate, todate)
contains
subroutine parse_fmt(s, fmt, t)
character(len=*), intent(in) :: s, fmt
integer, intent(inout) :: t(7)
integer :: i, p, w
i = 1
p = 1
do while (i <= len(fmt))
   if (fmt(i:i) == '%' .and. i < len(fmt)) then
      select case (fmt(i + 1:i + 1))
      case ('Y'); w = 4
      case default; w = 2
      end select
      select case (fmt(i + 1:i + 1))
      case ('Y'); read (s(p:p + w - 1), *) t(1)
      case ('m'); read (s(p:p + w - 1), *) t(2)
      case ('d'); read (s(p:p + w - 1), *) t(3)
      case ('H'); read (s(p:p + w - 1), *) t(4)
      case ('M'); read (s(p:p + w - 1), *) t(5)
      case ('S'); read (s(p:p + w - 1), *) t(6)
      end select
      p = p + w
      i = i + 2
   else
      p = p + 1
      i = i + 1
   end if
end do
end subroutine parse_fmt
end function read_generic_csv

!> a data feed from arrays of date numbers and prices
function make_data(dt, open, high, low, close, volume, openinterest, name, timeframe, &
   compression) result(d)
real(kind=dp), intent(in) :: dt(:), open(:), high(:), low(:), close(:)
real(kind=dp), intent(in), optional :: volume(:), openinterest(:)
character(len=*), intent(in), optional :: name
integer, intent(in), optional :: timeframe, compression
type(data_feed) :: d
real(kind=dp), allocatable :: v(:), oi(:)
allocate (v(size(dt)), oi(size(dt)))
v = 0
oi = 0
if (present(volume)) v = volume
if (present(openinterest)) oi = openinterest
call set_common(d, 'data', name, timeframe, compression)
call finish_feed(d, dt, open, high, low, close, v, oi, size(dt))
end function make_data

end module bt_feed
