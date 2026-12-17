!> Lines and indicators (backtrader's lines and indicators): a line is an array of
!> values, one per bar of its data, valid from its minimum period on (NaN before),
!> computed in full as backtrader's "once" mode computes it. The indicators here
!> do backtrader's arithmetic in its order, with math.fsum for sums, so values are
!> backtrader's bit for bit. Lines combine with lag, add, sub, mul, divide, gt, ...
module bt_lines
use bt_base
use bt_feed
use, intrinsic :: iso_c_binding, only: c_double
implicit none
private
public :: c_pow
public :: line_t, as_line, data_line, lag, add, sub, mul, divide, gt, lt, and_l, max_l, min_l, &
   abs_l, pow_l, scalar_mul, scalar_add, scalar_sub, scalar_div_by, &
   bt_average, bt_exp_smoothing, bt_weighted_average, bt_highest, bt_lowest, bt_sumn, &
   bt_sma, bt_ema, bt_smma, bt_wma, bt_nonzero_difference, bt_crossup, bt_crossdown, &
   bt_crossover, bt_truerange, bt_atr, bt_rsi, bt_macd, bt_stddev, bt_bollinger, &
   bt_stochastic, bt_momentum, bt_roc, bt_div_by_zero, bt_accum, bt_movav

!> a line: values and the minimum period (bars needed for the first value)
type :: line_t
   real(kind=dp), allocatable :: v(:)
   integer :: minperiod = 1
contains
   procedure :: at => line_at
end type line_t

interface
   !> C's pow, which Python's ** and pow use
   pure real(c_double) function c_pow(x, y) bind(C, name='pow')
      import :: c_double
      real(c_double), value :: x, y
   end function c_pow
end interface

integer, parameter, public :: movav_simple = 1, movav_exponential = 2, movav_smoothed = 3, &
   movav_weighted = 4

contains

!> the value at bar i of the line
real(kind=dp) function line_at(self, i)
class(line_t), intent(in) :: self
integer, intent(in) :: i
if (i < 1 .or. i > size(self%v)) then
   line_at = nan()
else
   line_at = self%v(i)
end if
end function line_at

!> a line of values valid from bar minperiod
function as_line(v, minperiod) result(l)
real(kind=dp), intent(in) :: v(:)
integer, intent(in), optional :: minperiod
type(line_t) :: l
l%v = v
l%minperiod = 1
if (present(minperiod)) l%minperiod = minperiod
end function as_line

!> a line of a data feed: 'open', 'high', 'low', 'close', 'volume', 'openinterest'
function data_line(d, name) result(l)
type(data_feed), intent(in) :: d
character(len=*), intent(in) :: name
type(line_t) :: l
select case (name)
case ('open'); l%v = d%v_open
case ('high'); l%v = d%v_high
case ('low'); l%v = d%v_low
case ('close'); l%v = d%v_close
case ('volume'); l%v = d%v_volume
case ('openinterest'); l%v = d%v_oi
case ('datetime'); l%v = d%v_dt
case default
   call bt_error('no line '//name)
end select
l%minperiod = 1
end function data_line

function blank(n, minperiod) result(l)
integer, intent(in) :: n, minperiod
type(line_t) :: l
allocate (l%v(n))
l%v = nan()
l%minperiod = minperiod
end function blank

!> the line k bars before (line(-k))
function lag(a, k) result(l)
type(line_t), intent(in) :: a
integer, intent(in) :: k
type(line_t) :: l
integer :: n
n = size(a%v)
l = blank(n, a%minperiod + k)
if (n > k) l%v(k + 1:) = a%v(1:n - k)
l%v(1:min(n, l%minperiod - 1)) = nan()
end function lag

!> the result of an operation on two lines: from the larger minimum period
subroutine binary(a, b, l, n)
type(line_t), intent(in) :: a, b
type(line_t), intent(out) :: l
integer, intent(out) :: n
n = size(a%v)
l = blank(n, max(a%minperiod, b%minperiod))
end subroutine binary

function add(a, b) result(l)
type(line_t), intent(in) :: a, b
type(line_t) :: l
integer :: n, i
call binary(a, b, l, n)
do i = l%minperiod, n
   l%v(i) = a%v(i) + b%v(i)
end do
end function add

function sub(a, b) result(l)
type(line_t), intent(in) :: a, b
type(line_t) :: l
integer :: n, i
call binary(a, b, l, n)
do i = l%minperiod, n
   l%v(i) = a%v(i) - b%v(i)
end do
end function sub

function mul(a, b) result(l)
type(line_t), intent(in) :: a, b
type(line_t) :: l
integer :: n, i
call binary(a, b, l, n)
do i = l%minperiod, n
   l%v(i) = a%v(i)*b%v(i)
end do
end function mul

!> a / b (Python would stop on a division by zero; here it gives inf or NaN)
function divide(a, b) result(l)
type(line_t), intent(in) :: a, b
type(line_t) :: l
integer :: n, i
call binary(a, b, l, n)
do i = l%minperiod, n
   l%v(i) = a%v(i)/b%v(i)
end do
end function divide

!> 1 where a > b, else 0
function gt(a, b) result(l)
type(line_t), intent(in) :: a, b
type(line_t) :: l
integer :: n, i
call binary(a, b, l, n)
do i = l%minperiod, n
   l%v(i) = merge(1.0_dp, 0.0_dp, a%v(i) > b%v(i))
end do
end function gt

function lt(a, b) result(l)
type(line_t), intent(in) :: a, b
type(line_t) :: l
integer :: n, i
call binary(a, b, l, n)
do i = l%minperiod, n
   l%v(i) = merge(1.0_dp, 0.0_dp, a%v(i) < b%v(i))
end do
end function lt

!> Python's (a and b) on floats
function and_l(a, b) result(l)
type(line_t), intent(in) :: a, b
type(line_t) :: l
integer :: n, i
call binary(a, b, l, n)
do i = l%minperiod, n
   if (a%v(i) /= 0 .or. is_nan(a%v(i))) then
      l%v(i) = b%v(i)
   else
      l%v(i) = a%v(i)
   end if
end do
end function and_l

!> Python's max(a, b): b if b > a, else a
function max_l(a, b) result(l)
type(line_t), intent(in) :: a, b
type(line_t) :: l
integer :: n, i
call binary(a, b, l, n)
do i = l%minperiod, n
   l%v(i) = merge(b%v(i), a%v(i), b%v(i) > a%v(i))
end do
end function max_l

function min_l(a, b) result(l)
type(line_t), intent(in) :: a, b
type(line_t) :: l
integer :: n, i
call binary(a, b, l, n)
do i = l%minperiod, n
   l%v(i) = merge(b%v(i), a%v(i), b%v(i) < a%v(i))
end do
end function min_l

function abs_l(a) result(l)
type(line_t), intent(in) :: a
type(line_t) :: l
l = a
l%v(l%minperiod:) = abs(a%v(l%minperiod:))
end function abs_l

!> a ** p (C's pow, as Python's)
function pow_l(a, p) result(l)
type(line_t), intent(in) :: a
real(kind=dp), intent(in) :: p
type(line_t) :: l
integer :: i
l = a
do i = l%minperiod, size(a%v)
   l%v(i) = c_pow(a%v(i), p)
end do
end function pow_l

!> c * a
function scalar_mul(c, a) result(l)
real(kind=dp), intent(in) :: c
type(line_t), intent(in) :: a
type(line_t) :: l
l = a
l%v(l%minperiod:) = c*a%v(l%minperiod:)
end function scalar_mul

!> a + c
function scalar_add(a, c) result(l)
type(line_t), intent(in) :: a
real(kind=dp), intent(in) :: c
type(line_t) :: l
l = a
l%v(l%minperiod:) = a%v(l%minperiod:) + c
end function scalar_add

!> c - a
function scalar_sub(c, a) result(l)
real(kind=dp), intent(in) :: c
type(line_t), intent(in) :: a
type(line_t) :: l
l = a
l%v(l%minperiod:) = c - a%v(l%minperiod:)
end function scalar_sub

!> c / a
function scalar_div_by(c, a) result(l)
real(kind=dp), intent(in) :: c
type(line_t), intent(in) :: a
type(line_t) :: l
l = a
l%v(l%minperiod:) = c/a%v(l%minperiod:)
end function scalar_div_by

! ---------------------------------------------------------------- basic operations

!> the mean of the last period values (Average: fsum / period)
function bt_average(a, period) result(l)
type(line_t), intent(in) :: a
integer, intent(in) :: period
type(line_t) :: l
integer :: i
l = blank(size(a%v), a%minperiod + period - 1)
do i = l%minperiod, size(a%v)
   l%v(i) = fsum(a%v(i - period + 1:i))/period
end do
end function bt_average

!> exponential smoothing (ExponentialSmoothing): seeded with the average of the
!> first period values, then prev * (1 - alpha) + value * alpha
function bt_exp_smoothing(a, period, alpha) result(l)
type(line_t), intent(in) :: a
integer, intent(in) :: period
real(kind=dp), intent(in), optional :: alpha
type(line_t) :: l
real(kind=dp) :: al, al1, prev
integer :: i
al = 2.0_dp/(1.0_dp + period)
if (present(alpha)) al = alpha
al1 = 1.0_dp - al
l = blank(size(a%v), a%minperiod + period - 1)
if (l%minperiod > size(a%v)) return
i = l%minperiod
l%v(i) = fsum(a%v(i - period + 1:i))/period
prev = l%v(i)
do i = l%minperiod + 1, size(a%v)
   prev = prev*al1 + a%v(i)*al
   l%v(i) = prev
end do
end function bt_exp_smoothing

!> coef * fsum(values * weights) over the last period values (WeightedAverage)
function bt_weighted_average(a, period, coef, weights) result(l)
type(line_t), intent(in) :: a
integer, intent(in) :: period
real(kind=dp), intent(in) :: coef, weights(:)
type(line_t) :: l
integer :: i
l = blank(size(a%v), a%minperiod + period - 1)
do i = l%minperiod, size(a%v)
   l%v(i) = coef*fsum(a%v(i - period + 1:i)*weights)
end do
end function bt_weighted_average

!> the highest of the last period values (Python's max)
function bt_highest(a, period) result(l)
type(line_t), intent(in) :: a
integer, intent(in) :: period
type(line_t) :: l
integer :: i, j
real(kind=dp) :: m
l = blank(size(a%v), a%minperiod + period - 1)
do i = l%minperiod, size(a%v)
   m = a%v(i - period + 1)
   do j = i - period + 2, i
      if (a%v(j) > m) m = a%v(j)
   end do
   l%v(i) = m
end do
end function bt_highest

function bt_lowest(a, period) result(l)
type(line_t), intent(in) :: a
integer, intent(in) :: period
type(line_t) :: l
integer :: i, j
real(kind=dp) :: m
l = blank(size(a%v), a%minperiod + period - 1)
do i = l%minperiod, size(a%v)
   m = a%v(i - period + 1)
   do j = i - period + 2, i
      if (a%v(j) < m) m = a%v(j)
   end do
   l%v(i) = m
end do
end function bt_lowest

!> the sum of the last period values (SumN, with fsum)
function bt_sumn(a, period) result(l)
type(line_t), intent(in) :: a
integer, intent(in) :: period
type(line_t) :: l
integer :: i
l = blank(size(a%v), a%minperiod + period - 1)
do i = l%minperiod, size(a%v)
   l%v(i) = fsum(a%v(i - period + 1:i))
end do
end function bt_sumn

!> the running sum, from seed (Accum)
function bt_accum(a, seed) result(l)
type(line_t), intent(in) :: a
real(kind=dp), intent(in), optional :: seed
type(line_t) :: l
real(kind=dp) :: prev
integer :: i
l = blank(size(a%v), a%minperiod)
prev = 0
if (present(seed)) prev = seed
do i = l%minperiod, size(a%v)
   prev = prev + a%v(i)
   l%v(i) = prev
end do
end function bt_accum

!> a / b, or zero where b is 0 (DivByZero)
function bt_div_by_zero(a, b, zero) result(l)
type(line_t), intent(in) :: a, b
real(kind=dp), intent(in), optional :: zero
type(line_t) :: l
integer :: n, i
real(kind=dp) :: z
z = 0
if (present(zero)) z = zero
call binary(a, b, l, n)
do i = l%minperiod, n
   if (b%v(i) /= 0) then
      l%v(i) = a%v(i)/b%v(i)
   else
      l%v(i) = z
   end if
end do
end function bt_div_by_zero

! ---------------------------------------------------------------- moving averages

!> the simple moving average (SMA)
function bt_sma(a, period) result(l)
type(line_t), intent(in) :: a
integer, intent(in), optional :: period
type(line_t) :: l
integer :: p
p = 30
if (present(period)) p = period
l = bt_average(a, p)
end function bt_sma

!> the exponential moving average (EMA): alpha 2 / (1 + period)
function bt_ema(a, period) result(l)
type(line_t), intent(in) :: a
integer, intent(in), optional :: period
type(line_t) :: l
integer :: p
p = 30
if (present(period)) p = period
l = bt_exp_smoothing(a, p, 2.0_dp/(1.0_dp + p))
end function bt_ema

!> the smoothed (Wilder's) moving average (SMMA): alpha 1 / period
function bt_smma(a, period) result(l)
type(line_t), intent(in) :: a
integer, intent(in), optional :: period
type(line_t) :: l
integer :: p
p = 30
if (present(period)) p = period
l = bt_exp_smoothing(a, p, 1.0_dp/p)
end function bt_smma

!> the weighted moving average (WMA): weights 1 to period
function bt_wma(a, period) result(l)
type(line_t), intent(in) :: a
integer, intent(in), optional :: period
type(line_t) :: l
integer :: p, k
p = 30
if (present(period)) p = period
l = bt_weighted_average(a, p, 2.0_dp/(p*(p + 1.0_dp)), [(real(k, dp), k=1, p)])
end function bt_wma

!> a moving average of a kind: movav_simple, _exponential, _smoothed, _weighted
function bt_movav(a, period, kind) result(l)
type(line_t), intent(in) :: a
integer, intent(in) :: period, kind
type(line_t) :: l
select case (kind)
case (movav_exponential); l = bt_ema(a, period)
case (movav_smoothed); l = bt_smma(a, period)
case (movav_weighted); l = bt_wma(a, period)
case default; l = bt_sma(a, period)
end select
end function bt_movav

! ---------------------------------------------------------------- crossovers

!> a - b, or the last nonzero difference where it is 0 (NonZeroDifference)
function bt_nonzero_difference(a, b) result(l)
type(line_t), intent(in) :: a, b
type(line_t) :: l
integer :: n, i
real(kind=dp) :: d, prev
call binary(a, b, l, n)
if (l%minperiod > n) return
i = l%minperiod
prev = a%v(i) - b%v(i)
l%v(i) = prev
do i = l%minperiod + 1, n
   d = a%v(i) - b%v(i)
   if (d /= 0) prev = d
   l%v(i) = prev
end do
end function bt_nonzero_difference

!> 1 where a crosses b upwards (CrossUp)
function bt_crossup(a, b) result(l)
type(line_t), intent(in) :: a, b
type(line_t) :: l, before, after, nzd
nzd = bt_nonzero_difference(a, b)
before = lag(nzd, 1)
before%v(before%minperiod:) = merge(1.0_dp, 0.0_dp, before%v(before%minperiod:) < 0.0_dp)
after = gt(a, b)
l = and_l(before, after)
end function bt_crossup

function bt_crossdown(a, b) result(l)
type(line_t), intent(in) :: a, b
type(line_t) :: l, before, after, nzd
nzd = bt_nonzero_difference(a, b)
before = lag(nzd, 1)
before%v(before%minperiod:) = merge(1.0_dp, 0.0_dp, before%v(before%minperiod:) > 0.0_dp)
after = lt(a, b)
l = and_l(before, after)
end function bt_crossdown

!> 1 where a crosses b upwards, -1 downwards, else 0 (CrossOver)
function bt_crossover(a, b) result(l)
type(line_t), intent(in) :: a, b
type(line_t) :: l
l = sub(bt_crossup(a, b), bt_crossdown(a, b))
end function bt_crossover

! ---------------------------------------------------------------- indicators

!> the true range: max(high, previous close) - min(low, previous close)
function bt_truerange(d) result(l)
type(data_feed), intent(in) :: d
type(line_t) :: l
type(line_t) :: pc
pc = lag(data_line(d, 'close'), 1)
l = sub(max_l(data_line(d, 'high'), pc), min_l(data_line(d, 'low'), pc))
end function bt_truerange

!> the average true range (ATR, smoothed by default)
function bt_atr(d, period, movav) result(l)
type(data_feed), intent(in) :: d
integer, intent(in), optional :: period, movav
type(line_t) :: l
integer :: p, k
p = 14
if (present(period)) p = period
k = movav_smoothed
if (present(movav)) k = movav
l = bt_movav(bt_truerange(d), p, k)
end function bt_atr

!> the relative strength index (RSI): 100 - 100 / (1 + maup / madown)
function bt_rsi(a, period, movav, lookback, safediv, safehigh, safelow) result(l)
type(line_t), intent(in) :: a
integer, intent(in), optional :: period, movav, lookback
logical, intent(in), optional :: safediv
real(kind=dp), intent(in), optional :: safehigh, safelow
type(line_t) :: l
type(line_t) :: up, down, maup, madown, rs, zero
integer :: p, k, lb, i
real(kind=dp) :: hi, lo, hrs, lrs
logical :: safe
p = 14; k = movav_smoothed; lb = 1; safe = .false.; hi = 100; lo = 50
if (present(period)) p = period
if (present(movav)) k = movav
if (present(lookback)) lb = lookback
if (present(safediv)) safe = safediv
if (present(safehigh)) hi = safehigh
if (present(safelow)) lo = safelow
zero = a
zero%v = 0
zero%minperiod = 1
up = max_l(sub(a, lag(a, lb)), zero)
down = max_l(sub(lag(a, lb), a), zero)
maup = bt_movav(up, p, k)
madown = bt_movav(down, p, k)
if (.not. safe) then
   rs = divide(maup, madown)
else
   hrs = rscalc(hi)
   lrs = rscalc(lo)
   call binary(maup, madown, rs, i)
   do i = rs%minperiod, size(rs%v)
      if (madown%v(i) == 0) then
         rs%v(i) = merge(lrs, hrs, maup%v(i) == 0)
      else
         rs%v(i) = maup%v(i)/madown%v(i)
      end if
   end do
end if
l = scalar_sub(100.0_dp, scalar_div_by(100.0_dp, scalar_add(rs, 1.0_dp)))
! 100 - 100 / (1 + rs): 1 + rs is added as 1.0 + rs
contains
real(kind=dp) function rscalc(r)
real(kind=dp), intent(in) :: r
if (r - 100.0_dp == 0) then
   rscalc = pos_inf()
else
   rscalc = (-100.0_dp/(r - 100.0_dp)) - 1.0_dp
end if
end function rscalc
end function bt_rsi

!> MACD: the difference of two moving averages, its signal line and histogram
subroutine bt_macd(a, macd, signal, histo, period_me1, period_me2, period_signal, movav)
type(line_t), intent(in) :: a
type(line_t), intent(out) :: macd, signal
type(line_t), intent(out), optional :: histo
integer, intent(in), optional :: period_me1, period_me2, period_signal, movav
integer :: p1, p2, ps, k
p1 = 12; p2 = 26; ps = 9; k = movav_exponential
if (present(period_me1)) p1 = period_me1
if (present(period_me2)) p2 = period_me2
if (present(period_signal)) ps = period_signal
if (present(movav)) k = movav
macd = sub(bt_movav(a, p1, k), bt_movav(a, p2, k))
signal = bt_movav(macd, ps, k)
if (present(histo)) histo = sub(macd, signal)
end subroutine bt_macd

!> the standard deviation (StandardDeviation): sqrt(|mean(x^2) - mean(x)^2|)
function bt_stddev(a, period, mean, movav, safepow) result(l)
type(line_t), intent(in) :: a
integer, intent(in), optional :: period, movav
type(line_t), intent(in), optional :: mean
logical, intent(in), optional :: safepow
type(line_t) :: l
type(line_t) :: m, meansq, sqmean, d
integer :: p, k
logical :: safe
p = 20; k = movav_simple; safe = .true.
if (present(period)) p = period
if (present(movav)) k = movav
if (present(safepow)) safe = safepow
if (present(mean)) then
   m = mean
else
   m = bt_movav(a, p, k)
end if
meansq = bt_movav(pow_l(a, 2.0_dp), p, k)
sqmean = pow_l(m, 2.0_dp)
d = sub(meansq, sqmean)
if (safe) d = abs_l(d)
l = pow_l(d, 0.5_dp)
end function bt_stddev

!> Bollinger bands: the moving average and devfactor standard deviations around it
subroutine bt_bollinger(a, mid, top, bot, period, devfactor, movav)
type(line_t), intent(in) :: a
type(line_t), intent(out) :: mid, top, bot
integer, intent(in), optional :: period, movav
real(kind=dp), intent(in), optional :: devfactor
type(line_t) :: sd
integer :: p, k
real(kind=dp) :: f
p = 20; k = movav_simple; f = 2
if (present(period)) p = period
if (present(movav)) k = movav
if (present(devfactor)) f = devfactor
mid = bt_movav(a, p, k)
sd = scalar_mul(f, bt_stddev(a, p, mid, k))
top = add(mid, sd)
bot = sub(mid, sd)
end subroutine bt_bollinger

!> the stochastic oscillator (Stochastic): %K the moving average of the fast %K,
!> %D its moving average; fast gives StochasticFast's lines
subroutine bt_stochastic(d, percK, percD, period, period_dfast, period_dslow, movav, fast, &
   safediv, safezero)
type(data_feed), intent(in) :: d
type(line_t), intent(out) :: percK, percD
integer, intent(in), optional :: period, period_dfast, period_dslow, movav
logical, intent(in), optional :: fast, safediv
real(kind=dp), intent(in), optional :: safezero
type(line_t) :: hh, ll, knum, kden, k, dl
integer :: p, pf, ps, mk
logical :: is_fast, safe
p = 14; pf = 3; ps = 3; mk = movav_simple; is_fast = .false.; safe = .false.
if (present(period)) p = period
if (present(period_dfast)) pf = period_dfast
if (present(period_dslow)) ps = period_dslow
if (present(movav)) mk = movav
if (present(fast)) is_fast = fast
if (present(safediv)) safe = safediv
hh = bt_highest(data_line(d, 'high'), p)
ll = bt_lowest(data_line(d, 'low'), p)
knum = sub(data_line(d, 'close'), ll)
kden = sub(hh, ll)
if (safe) then
   k = scalar_mul(100.0_dp, bt_div_by_zero(knum, kden, safezero))
else
   k = scalar_mul(100.0_dp, divide(knum, kden))
end if
dl = bt_movav(k, pf, mk)
if (is_fast) then
   percK = k
   percD = dl
else
   percK = dl
   percD = bt_movav(percK, ps, mk)
end if
end subroutine bt_stochastic

!> momentum: value - value period bars before
function bt_momentum(a, period) result(l)
type(line_t), intent(in) :: a
integer, intent(in), optional :: period
type(line_t) :: l
integer :: p
p = 12
if (present(period)) p = period
l = sub(a, lag(a, p))
end function bt_momentum

!> the rate of change: (value - value period bars before) / that value
function bt_roc(a, period) result(l)
type(line_t), intent(in) :: a
integer, intent(in), optional :: period
type(line_t) :: l
type(line_t) :: dp_
integer :: p
p = 12
if (present(period)) p = period
dp_ = lag(a, p)
l = divide(sub(a, dp_), dp_)
end function bt_roc

end module bt_lines
