!> Resampling of data to a larger time frame (backtrader's Resampler in
!> resamplerfilter.py), as it happens when data are preloaded: the source bars are
!> passed one by one through the resampler, and the bars it delivers form the new
!> data feed.
module bt_resample
use bt_base
use bt_feed
implicit none
private
public :: resample_data, replay_data

!> the bar being built (_Bar); open NaN while empty
type :: bar_t
   real(kind=dp) :: open = 0, high = 0, low = 0, close = 0, volume = 0, oi = 0, datetime = 0
end type bar_t

real(kind=dp), parameter :: maxdate = 3652059.0_dp - 2   !< date2num(datetime.max) - 2

contains

subroutine bstart(b)
type(bar_t), intent(inout) :: b
b%close = nan()
b%low = pos_inf()
b%high = neg_inf()
b%open = nan()
b%volume = 0
b%oi = 0
b%datetime = maxdate + 0.99999999998842_dp
end subroutine bstart

logical function isopen(b)
type(bar_t), intent(in) :: b
isopen = .not. is_nan(b%open)
end function isopen

!> data feed src resampled to timeframe and compression; bar2edge, adjbartime,
!> rightedge, boundoff and takelate as backtrader's resampledata
function resample_data(src, timeframe, compression, bar2edge, adjbartime, rightedge, boundoff, &
   takelate, name) result(r)
type(data_feed), intent(in) :: src
integer, intent(in) :: timeframe
integer, intent(in), optional :: compression, boundoff
logical, intent(in), optional :: bar2edge, adjbartime, rightedge, takelate
character(len=*), intent(in), optional :: name
type(data_feed) :: r
type(bar_t) :: bar
type(data_feed) :: cur
real(kind=dp), allocatable :: odt(:), oo(:), oh(:), ol(:), oc(:), ov(:), ooi(:)
integer, allocatable :: otrig(:), member(:)
integer :: comp, boff, compcount, k, nout
logical :: b2e, adj, redge, tlate, subdays, subweeks, componly, doadjusttime, has_nexteos
logical :: consumed, onedge, docheckover, cond
integer(int64) :: nexteos, lasteos
real(kind=dp) :: nextdteos, lastdteos, rdt
comp = 1; boff = 0; b2e = .true.; adj = .true.; redge = .true.; tlate = .true.
if (present(compression)) comp = compression
if (present(boundoff)) boff = boundoff
if (present(bar2edge)) b2e = bar2edge
if (present(adjbartime)) adj = adjbartime
if (present(rightedge)) redge = rightedge
if (present(takelate)) tlate = takelate
subdays = tf_ticks < timeframe .and. timeframe < tf_days
subweeks = timeframe < tf_weeks
componly = .not. subdays .and. src%timeframe == timeframe .and. mod(comp, src%compression) == 0
doadjusttime = b2e .and. adj .and. subweeks
call bstart(bar)
compcount = 0
has_nexteos = .false.
nextdteos = neg_inf()
lastdteos = 0
lasteos = 0
allocate (odt(0), oo(0), oh(0), ol(0), oc(0), ov(0), ooi(0), otrig(0), member(src%n()))
cur = src
cur%idx = 1
nout = 0
do k = 1, src%n()
   ! the current raw bar
   cur%v_dt = [src%v_dt(k)]
   cur%v_open = [src%v_open(k)]
   cur%v_high = [src%v_high(k)]
   cur%v_low = [src%v_low(k)]
   cur%v_close = [src%v_close(k)]
   cur%v_volume = [src%v_volume(k)]
   cur%v_oi = [src%v_oi(k)]
   rdt = src%v_dt(k)
   consumed = .false.
   onedge = .false.
   docheckover = .true.
   ! late data (subdays only): taken into the bar
   if (subdays .and. nout >= 1) then
      if (rdt <= odt(nout)) then
         if (tlate) then
            call bupdate(bar, k)
            bar%datetime = odt(nout) + 0.000001_dp
         end if
         cycle
      end if
   end if
   if (componly) then
      call cur%getnexteos(nexteos, lastdteos)
      consumed = .true.
   else
      call dataonedge(onedge, docheckover)
      consumed = onedge
   end if
   if (consumed) call bupdate(bar, k)
   cond = isopen(bar)
   if (cond) then
      if (.not. onedge) then
         if (docheckover) cond = checkbarover()
      end if
   end if
   if (cond) then
      if (.not. onedge .and. doadjusttime) call adjusttime(.true.)
      call deliver()
      call bstart(bar)
   end if
   if (.not. consumed) call bupdate(bar, k)
end do
! the last bar (Resampler.last)
k = src%n() + 1
if (isopen(bar)) then
   if (doadjusttime) call adjusttime(.false.)
   call deliver()
end if
r = src
r%v_dt = odt
r%v_open = oo
r%v_high = oh
r%v_low = ol
r%v_close = oc
r%v_volume = ov
r%v_oi = ooi
r%idx = 0
r%timeframe = timeframe
r%compression = comp
r%resampling = .true.
r%rs_trigger = otrig
r%rs_member = member
r%rs_forceable = timeframe <= tf_days
r%rs_parent = 0
if (present(name)) r%name = name
contains
subroutine bupdate(b, i)
type(bar_t), intent(inout) :: b
integer, intent(in) :: i
member(i) = nout + 1
b%datetime = src%v_dt(i)
b%high = merge(src%v_high(i), b%high, src%v_high(i) > b%high)
b%low = merge(src%v_low(i), b%low, src%v_low(i) < b%low)
b%close = src%v_close(i)
b%volume = b%volume + src%v_volume(i)
b%oi = src%v_oi(i)
if (is_nan(b%open)) b%open = src%v_open(i)
end subroutine bupdate
subroutine deliver()
nout = nout + 1
otrig = [otrig, k]
odt = [odt, bar%datetime]
oo = [oo, bar%open]
oh = [oh, bar%high]
ol = [ol, bar%low]
oc = [oc, bar%close]
ov = [ov, bar%volume]
ooi = [ooi, bar%oi]
end subroutine deliver
subroutine eosset()
if (.not. has_nexteos) then
   call cur%getnexteos(nexteos, nextdteos)
   has_nexteos = .true.
end if
end subroutine eosset
logical function eoscheck(exact) result(ret)
logical, intent(in) :: exact
logical :: equal, grter
call eosset()
equal = rdt == nextdteos
grter = rdt > nextdteos
if (exact) then
   ret = equal
else if (grter) then
   ret = isopen(bar) .and. bar%datetime <= nextdteos
else
   ret = equal
end if
if (ret) then
   lasteos = nexteos
   lastdteos = nextdteos
   has_nexteos = .false.
   nextdteos = neg_inf()
end if
end function eoscheck
subroutine gettmpoint(x, point, restpoint)
real(kind=dp), intent(in) :: x
integer(int64), intent(out) :: point, restpoint
integer :: hh, mm, ss, us
call num2time(x, hh, mm, ss, us)
point = hh*60 + mm
restpoint = 0
if (timeframe < tf_minutes) then
   point = point*60 + ss
   if (timeframe < tf_seconds) then
      point = point*1000000 + us
   else
      restpoint = us
   end if
else
   restpoint = ss + us
end if
point = point + boff
end subroutine gettmpoint
subroutine dataonedge(ret, docheck)
logical, intent(out) :: ret, docheck
integer(int64) :: point, prest
integer :: o
docheck = .true.
ret = .false.
if (.not. subweeks) then
   if (.not. allocated(src%calendar)) return
   o = dt_date(rdt)
   select case (timeframe)
   case (tf_weeks); ret = src%calendar%last_weekday(o)
   case (tf_months); ret = src%calendar%last_monthday(o)
   case (tf_years); ret = src%calendar%last_yearday(o)
   end select
   if (ret) then
      docheck = .false.
      compcount = compcount + 1
      ret = mod(compcount, comp) == 0
   end if
   return
end if
if (eoscheck(.true.)) then
   ret = .true.
   return
end if
if (subdays) then
   call gettmpoint(rdt, point, prest)
   if (prest /= 0) return
   ret = mod(point, int(comp, int64)) == 0
end if
end subroutine dataonedge
logical function checkbarover() result(isover)
isover = .false.
if (.not. componly) then
   if (.not. barover()) return
end if
if (subdays .and. b2e) then
   isover = .true.
else
   compcount = compcount + 1
   if (mod(compcount, comp) == 0) isover = .true.
end if
end function checkbarover
logical function barover() result(ret)
integer :: iy, iw, id, by, bw, bd, y, m, d, y2, m2, d2
integer(int64) :: point, barpoint, rest
select case (timeframe)
case (tf_ticks)
   ret = isopen(bar)
case (tf_days)
   ret = eoscheck(.false.)
case (tf_weeks)
   if (.not. allocated(src%calendar)) then
      call isocalendar(dt_date(bar%datetime), iy, iw, id)
      call isocalendar(dt_date(rdt), by, bw, bd)
      ret = by*100 + bw > iy*100 + iw
   else
      ret = src%calendar%last_weekday(dt_date(rdt))
   end if
case (tf_months)
   call from_ordinal(dt_date(bar%datetime), y, m, d)
   call from_ordinal(dt_date(rdt), y2, m2, d2)
   ret = y2*100 + m2 > y*100 + m
case (tf_years)
   call from_ordinal(dt_date(bar%datetime), y, m, d)
   call from_ordinal(dt_date(rdt), y2, m2, d2)
   ret = y2 > y
case default
   ret = .true.
   if (eoscheck(.false.)) return
   ret = .false.
   if (rdt < bar%datetime) return
   call gettmpoint(bar%datetime, point, rest)
   call gettmpoint(rdt, barpoint, rest)
   if (barpoint > point) then
      if (.not. b2e .or. comp == 1) then
         ret = .true.
      else if (barpoint/comp > point/comp) then
         ret = .true.
      end if
   end if
end select
end function barover
!> the time of the bar at the edge of its period (_calcadjtime)
real(kind=dp) function calcadjtime() result(dtnum)
integer(int64) :: point, rest, ph, pm, ps, pus, t
integer :: o, extradays
if (.not. has_nexteos) then
   dtnum = lastdteos
   return
end if
t = num_to_dtime(bar%datetime)
call gettmpoint(bar%datetime, point, rest)
point = point/comp
if (redge) point = point + 1
point = point*comp
ps = 0; pus = 0
select case (timeframe)
case (tf_minutes)
   ph = point/60; pm = mod(point, 60_int64)
case (tf_seconds)
   ph = point/3600; pm = mod(point, 3600_int64); ps = mod(pm, 60_int64); pm = pm/60
case (tf_days)
   rest = dtime_time_us(nexteos)
   ph = rest/3600000000_int64
   pm = mod(rest, 3600000000_int64)/60000000_int64
   ps = mod(rest, 60000000_int64)/1000000_int64
   pus = mod(rest, 1000000_int64)
case default
   ph = point/3600000000_int64
   pm = mod(point, 3600000000_int64)/60000000_int64
   ps = mod(point, 60000000_int64)/1000000_int64
   pus = mod(point, 1000000_int64)
end select
extradays = 0
if (ph > 23) then
   extradays = int(ph/24)
   ph = mod(ph, 24_int64)
end if
o = dtime_ordinal(t) + extradays
dtnum = dtime_to_num(dtime_of(o, int(ph), int(pm), int(ps), int(pus)))
end function calcadjtime
subroutine adjusttime(greater)
logical, intent(in) :: greater
real(kind=dp) :: dtnum
dtnum = calcadjtime()
if (greater .and. dtnum <= bar%datetime) return
bar%datetime = dtnum
end subroutine adjusttime
end function resample_data

!> data feed src replayed in timeframe and compression (replaydata): its bars are
!> built tick by tick from the source bars, which the run delivers one by one
function replay_data(src, timeframe, compression, bar2edge, rightedge, boundoff, takelate, &
   name) result(r)
type(data_feed), intent(in) :: src
integer, intent(in) :: timeframe
integer, intent(in), optional :: compression, boundoff
logical, intent(in), optional :: bar2edge, rightedge, takelate
character(len=*), intent(in), optional :: name
type(data_feed) :: r
integer :: k, nt, b
r = resample_data(src, timeframe, compression, bar2edge, .false., rightedge, boundoff, takelate, &
   name)
nt = src%n()
r%resampling = .false.
r%replaying = .true.
r%rp_bar = r%rs_member
allocate (r%rp_dt(nt), r%rp_o(nt), r%rp_h(nt), r%rp_l(nt), r%rp_c(nt), r%rp_v(nt), r%rp_oi(nt))
r%tk_o = src%v_open
r%tk_h = src%v_high
r%tk_l = src%v_low
r%tk_c = src%v_close
b = 0
do k = 1, nt
   if (r%rp_bar(k) /= b) then
      b = r%rp_bar(k)
      r%rp_o(k) = src%v_open(k)
      r%rp_h(k) = src%v_high(k)
      r%rp_l(k) = src%v_low(k)
      r%rp_v(k) = src%v_volume(k)
   else
      r%rp_o(k) = r%rp_o(k - 1)
      r%rp_h(k) = merge(src%v_high(k), r%rp_h(k - 1), src%v_high(k) > r%rp_h(k - 1))
      r%rp_l(k) = merge(src%v_low(k), r%rp_l(k - 1), src%v_low(k) < r%rp_l(k - 1))
      r%rp_v(k) = r%rp_v(k - 1) + src%v_volume(k)
   end if
   r%rp_dt(k) = src%v_dt(k)
   r%rp_c(k) = src%v_close(k)
   r%rp_oi(k) = src%v_oi(k)
end do
r%rp_t = 0
end function replay_data

end module bt_resample
