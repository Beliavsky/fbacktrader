!> A tearsheet of a run as CSV files (in the place of PyFolio's charts): the
!> quantstats metrics, monthly returns and drawdowns (through fquantstats), and the
!> equity curve, trades, transactions and positions of the run.
module bt_tearsheet
use bt_base
use bt_feed
use bt_broker
use bt_strategy
use quantstats, only: tseries, metrics_table, qs_metrics => metrics, write_metrics_csv, &
   write_monthly_returns_csv, write_drawdowns_csv
implicit none
private
public :: daily_returns, write_tearsheet_csv, returns_series

contains

!> the returns of the portfolio by calendar day (as TimeReturn by days, which
!> PyFolio's analyzer uses): dates as ordinals and returns, the first relative to
!> the starting cash
subroutine daily_returns(s, days, rets)
class(strategy_t), intent(in) :: s
integer, allocatable, intent(out) :: days(:)
real(kind=dp), allocatable, intent(out) :: rets(:)
real(kind=dp), allocatable :: last(:)
real(kind=dp) :: start
integer :: k, d
allocate (days(0), last(0))
do k = 1, size(s%hist_dt)
   d = dt_date(s%hist_dt(k))
   if (size(days) > 0) then
      if (days(size(days)) == d) then
         last(size(last)) = s%hist_value(k)
         cycle
      end if
   end if
   days = [days, d]
   last = [last, s%hist_value(k)]
end do
allocate (rets(size(days)))
start = s%broker%startingcash
do k = 1, size(days)
   rets(k) = last(k)/start - 1.0_dp
   start = last(k)
end do
end subroutine daily_returns

!> the daily returns as a series of fquantstats (days since 1970-01-01)
function returns_series(s) result(r)
class(strategy_t), intent(in) :: s
type(tseries) :: r
integer, allocatable :: days(:)
real(kind=dp), allocatable :: rets(:)
call daily_returns(s, days, rets)
r%dates = days - 719163
r%values = rets
r%name = s%class_name()
end function returns_series

!> write the tearsheet of strategy s (after a run) as CSV files in directory dir
!> (which must exist; '' for the current one): metrics.csv, monthly_returns.csv,
!> drawdowns.csv, equity.csv, trades.csv, transactions.csv and positions.csv. With a
!> benchmark (daily returns, days since 1970), the metrics compare with it; rf is
!> the yearly risk-free rate
subroutine write_tearsheet_csv(s, dir, benchmark, rf, title)
class(strategy_t), intent(in) :: s
character(len=*), intent(in) :: dir
type(tseries), intent(in), optional :: benchmark
real(kind=dp), intent(in), optional :: rf
character(len=*), intent(in), optional :: title
type(tseries) :: r
type(metrics_table) :: t
character(len=:), allocatable :: p, ttl
real(kind=dp) :: rate
integer :: u, k, d, b
real(kind=dp) :: ret, prev
p = dir
if (len(p) > 0) then
   if (p(len(p):len(p)) /= '/' .and. p(len(p):len(p)) /= '\') p = p//'/'
end if
rate = 0
if (present(rf)) rate = rf
ttl = s%class_name()
if (present(title)) ttl = title
r = returns_series(s)
! the quantstats tables
if (present(benchmark)) then
   t = qs_metrics(r, benchmark, rate, 'full', strategy_title=ttl, benchmark_title='Benchmark')
else
   t = qs_metrics(r, rf=rate, mode='full', strategy_title=ttl)
end if
call write_metrics_csv(p//'metrics.csv', t)
call write_monthly_returns_csv(p//'monthly_returns.csv', r)
call write_drawdowns_csv(p//'drawdowns.csv', r)
! the equity curve
open (newunit=u, file=p//'equity.csv', status='replace', action='write')
write (u, '(a)') 'datetime,cash,value,return'
prev = s%broker%startingcash
do k = 1, size(s%hist_dt)
   ret = s%hist_value(k)/prev - 1.0_dp
   prev = s%hist_value(k)
   write (u, '(a,3(",",g0))') tstr(s%hist_dt(k)), s%hist_cash(k), s%hist_value(k), ret
end do
close (u)
! closed trades
open (newunit=u, file=p//'trades.csv', status='replace', action='write')
write (u, '(a)') 'ref,data,tradeid,direction,opened,closed,size,price,pnl,pnlcomm,commission,bars'
do k = 1, size(s%trades)
   associate (tr => s%trades(k))
      if (tr%status /= trade_closed) cycle
      write (u, '(i0,",",a,",",i0,",",a,",",a,",",a,5(",",g0),",",i0)') tr%ref, &
         trim(s%datas(tr%data)%name), tr%tradeid, merge('long ', 'short', tr%long), &
         tstr(tr%dtopen), tstr(tr%dtclose), tr%peak_size, tr%price, tr%pnl, tr%pnlcomm, &
         tr%commission, tr%barlen
   end associate
end do
close (u)
! every execution
open (newunit=u, file=p//'transactions.csv', status='replace', action='write')
write (u, '(a)') 'datetime,order,data,size,price,value,commission'
do k = 1, size(s%orders_hist)
   associate (o => s%orders_hist(k))
      do b = o%executed%p1 + 1, o%executed%p2
         associate (e => o%executed%exbits(b))
            write (u, '(a,",",i0,",",a,4(",",g0))') tstr(e%dt), o%ref, &
               trim(s%datas(o%data)%name), e%size, e%price, e%value, e%comm
         end associate
      end do
   end associate
end do
close (u)
! the value of each position and the cash after each bar
open (newunit=u, file=p//'positions.csv', status='replace', action='write')
write (u, '(a)', advance='no') 'datetime'
do d = 1, size(s%datas)
   write (u, '(a)', advance='no') ','//trim(s%datas(d)%name)
end do
write (u, '(a)') ',cash'
do k = 1, size(s%hist_dt)
   write (u, '(a)', advance='no') tstr(s%hist_dt(k))
   do d = 1, size(s%datas)
      write (u, '(",",g0)', advance='no') s%hist_pos(k, d)
   end do
   write (u, '(",",g0)') s%hist_cash(k)
end do
close (u)
contains
!> a date (daily data and longer) or date and time to the second
function tstr(x) result(t)
real(kind=dp), intent(in) :: x
character(len=:), allocatable :: t
if (s%datas(1)%timeframe >= tf_days) then
   t = date_str(x)
else
   t = dt_str(x)
   if (len(t) > 19) t = t(1:19)
end if
end function tstr
end subroutine write_tearsheet_csv

end module bt_tearsheet
