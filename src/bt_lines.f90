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
public :: c_pow, if_l, const_l, bt_dema, bt_tema, bt_hma, bt_zlema, bt_kama, bt_envelope, &
   bt_ppo, find_first_index, bt_aroon, bt_cci, bt_directional, bt_williams_r, bt_williams_ad, &
   bt_ultimate, bt_trix, bt_dpo, bt_percent_change, bt_percent_rank, bt_awesome, bt_accdec, &
   bt_vortex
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

! ---------------------------------------------------------------- more indicators

!> c ? a : b elementwise (If), from the largest minimum period
function if_l(c, a, b) result(l)
type(line_t), intent(in) :: c, a, b
type(line_t) :: l
integer :: i
l%v = c%v
l%minperiod = max(c%minperiod, a%minperiod, b%minperiod)
l%v = nan()
do i = l%minperiod, size(c%v)
   if (c%v(i) /= 0 .or. is_nan(c%v(i))) then
      l%v(i) = a%v(i)
   else
      l%v(i) = b%v(i)
   end if
end do
end function if_l

!> a line of a constant value
function const_l(a, x) result(l)
type(line_t), intent(in) :: a
real(kind=dp), intent(in) :: x
type(line_t) :: l
l%v = a%v
l%v = x
l%minperiod = 1
end function const_l

!> the double exponential moving average (DEMA): 2 ema - ema(ema)
function bt_dema(a, period) result(l)
type(line_t), intent(in) :: a
integer, intent(in), optional :: period
type(line_t) :: l, e1
integer :: p
p = 30
if (present(period)) p = period
e1 = bt_ema(a, p)
l = sub(scalar_mul(2.0_dp, e1), bt_ema(e1, p))
end function bt_dema

!> the triple exponential moving average (TEMA): 3 e1 - 3 e2 + e3
function bt_tema(a, period) result(l)
type(line_t), intent(in) :: a
integer, intent(in), optional :: period
type(line_t) :: l, e1, e2, e3
integer :: p
p = 30
if (present(period)) p = period
e1 = bt_ema(a, p)
e2 = bt_ema(e1, p)
e3 = bt_ema(e2, p)
l = add(sub(scalar_mul(3.0_dp, e1), scalar_mul(3.0_dp, e2)), e3)
end function bt_tema

!> the Hull moving average (HMA): wma(2 wma(period/2) - wma(period), sqrt(period))
function bt_hma(a, period) result(l)
type(line_t), intent(in) :: a
integer, intent(in), optional :: period
type(line_t) :: l
integer :: p
p = 30
if (present(period)) p = period
l = bt_wma(sub(scalar_mul(2.0_dp, bt_wma(a, p/2)), bt_wma(a, p)), &
   int(c_pow(real(p, dp), 0.5_dp)))
end function bt_hma

!> the zero-lag exponential moving average (ZLEMA): ema of 2 x - x((period-1)/2 ago)
function bt_zlema(a, period) result(l)
type(line_t), intent(in) :: a
integer, intent(in), optional :: period
type(line_t) :: l
integer :: p
p = 30
if (present(period)) p = period
l = bt_ema(sub(scalar_mul(2.0_dp, a), lag(a, (p - 1)/2)), p)
end function bt_zlema

!> Kaufman's adaptive moving average (KAMA): exponential smoothing with
!> (er (fast - slow) + slow)^2 from the efficiency ratio er
function bt_kama(a, period, fast, slow) result(l)
type(line_t), intent(in) :: a
integer, intent(in), optional :: period, fast, slow
type(line_t) :: l, direction, volatility, er, sc
real(kind=dp) :: f, s, prev
integer :: p, pf, ps, i, mp
p = 30; pf = 2; ps = 30
if (present(period)) p = period
if (present(fast)) pf = fast
if (present(slow)) ps = slow
direction = sub(a, lag(a, p))
volatility = bt_sumn(abs_l(sub(a, lag(a, 1))), p)
er = abs_l(divide(direction, volatility))
f = 2.0_dp/(pf + 1.0_dp)
s = 2.0_dp/(ps + 1.0_dp)
sc = pow_l(scalar_add(scalar_mul(f - s, er), s), 2.0_dp)
! ExponentialSmoothingDynamic: the seed is the average of the first period values
mp = a%minperiod + p - 1 + max(0, sc%minperiod - p)
l%v = a%v
l%v = nan()
l%minperiod = mp
if (mp > size(a%v)) return
i = mp
l%v(i) = fsum(a%v(i - p + 1:i))/p
prev = l%v(i)
do i = mp + 1, size(a%v)
   prev = prev*(1.0_dp - sc%v(i)) + a%v(i)*sc%v(i)
   l%v(i) = prev
end do
end function bt_kama

!> envelope bands perc percent above and below a line (Envelope)
subroutine bt_envelope(a, top, bot, perc)
type(line_t), intent(in) :: a
type(line_t), intent(out) :: top, bot
real(kind=dp), intent(in), optional :: perc
real(kind=dp) :: p
p = 2.5_dp
if (present(perc)) p = perc
p = p/100.0_dp
top = a
top%v(a%minperiod:) = a%v(a%minperiod:)*(1.0_dp + p)
bot = a
bot%v(a%minperiod:) = a%v(a%minperiod:)*(1.0_dp - p)
end subroutine bt_envelope

!> the price oscillator (PriceOscillator, ma1 - ma2) and the percentage price
!> oscillator (PercentagePriceOscillator: ppo, its signal and histogram)
subroutine bt_ppo(a, po, ppo, signal, histo, period1, period2, period_signal, movav, short)
type(line_t), intent(in) :: a
type(line_t), intent(out) :: po
type(line_t), intent(out), optional :: ppo, signal, histo
integer, intent(in), optional :: period1, period2, period_signal, movav
logical, intent(in), optional :: short
type(line_t) :: ma1, ma2, pp, sg
integer :: p1, p2, ps, k
logical :: sh
p1 = 12; p2 = 26; ps = 9; k = movav_exponential; sh = .false.
if (present(period1)) p1 = period1
if (present(period2)) p2 = period2
if (present(period_signal)) ps = period_signal
if (present(movav)) k = movav
if (present(short)) sh = short
ma1 = bt_movav(a, p1, k)
ma2 = bt_movav(a, p2, k)
po = sub(ma1, ma2)
if (sh) then
   pp = divide(scalar_mul(100.0_dp, po), ma1)
else
   pp = divide(scalar_mul(100.0_dp, po), ma2)
end if
sg = bt_movav(pp, ps, k)
if (present(ppo)) ppo = pp
if (present(signal)) signal = sg
if (present(histo)) histo = sub(pp, sg)
end subroutine bt_ppo

!> the bars since the highest (or lowest) of the last period values, the latest one
!> first (FindFirstIndexHighest / Lowest)
function find_first_index(a, period, highest) result(l)
type(line_t), intent(in) :: a
integer, intent(in) :: period
logical, intent(in) :: highest
type(line_t) :: l
integer :: i, j
real(kind=dp) :: m
l%v = a%v
l%v = nan()
l%minperiod = a%minperiod + period - 1
do i = l%minperiod, size(a%v)
   m = a%v(i - period + 1)
   do j = i - period + 2, i
      if (highest) then
         if (a%v(j) > m) m = a%v(j)
      else
         if (a%v(j) < m) m = a%v(j)
      end if
   end do
   do j = i, i - period + 1, -1
      if (a%v(j) == m) then
         l%v(i) = i - j
         exit
      end if
   end do
end do
end function find_first_index

!> Aroon up and down (AroonUpDown) and the oscillator, up - down
subroutine bt_aroon(d, up, down, osc, period)
type(data_feed), intent(in) :: d
type(line_t), intent(out) :: up, down
type(line_t), intent(out), optional :: osc
integer, intent(in), optional :: period
integer :: p
p = 14
if (present(period)) p = period
up = scalar_mul(100.0_dp/p, scalar_sub(real(p, dp), find_first_index(data_line(d, 'high'), &
   p + 1, .true.)))
down = scalar_mul(100.0_dp/p, scalar_sub(real(p, dp), find_first_index(data_line(d, 'low'), &
   p + 1, .false.)))
if (present(osc)) osc = sub(up, down)
end subroutine bt_aroon

!> the commodity channel index (CCI)
function bt_cci(d, period, factor, movav) result(l)
type(data_feed), intent(in) :: d
integer, intent(in), optional :: period, movav
real(kind=dp), intent(in), optional :: factor
type(line_t) :: l, tp, tpmean, dev, meandev
integer :: p, k
real(kind=dp) :: f
p = 20; k = movav_simple; f = 0.015_dp
if (present(period)) p = period
if (present(movav)) k = movav
if (present(factor)) f = factor
tp = add(add(data_line(d, 'high'), data_line(d, 'low')), data_line(d, 'close'))
tp%v(tp%minperiod:) = tp%v(tp%minperiod:)/3.0_dp
tpmean = bt_movav(tp, p, k)
dev = sub(tp, tpmean)
meandev = bt_movav(abs_l(sub(tp, tpmean)), p, k)
l = divide(dev, scalar_mul(f, meandev))
end function bt_cci

!> the directional movement indicators: +DI, -DI, ADX and ADXR
!> (DirectionalMovement)
subroutine bt_directional(d, plusdi, minusdi, adx, adxr, period, movav)
type(data_feed), intent(in) :: d
type(line_t), intent(out) :: plusdi, minusdi
type(line_t), intent(out), optional :: adx, adxr
integer, intent(in), optional :: period, movav
type(line_t) :: atr, hi, lo, upmove, downmove, zero, plusdm, minusdm, dx, ax
integer :: p, k
p = 14; k = movav_smoothed
if (present(period)) p = period
if (present(movav)) k = movav
atr = bt_atr(d, p, k)
hi = data_line(d, 'high')
lo = data_line(d, 'low')
upmove = sub(hi, lag(hi, 1))
downmove = sub(lag(lo, 1), lo)
zero = const_l(hi, 0.0_dp)
plusdm = if_l(and_l(gt(upmove, downmove), gt(upmove, zero)), upmove, zero)
minusdm = if_l(and_l(gt(downmove, upmove), gt(downmove, zero)), downmove, zero)
plusdi = divide(scalar_mul(100.0_dp, bt_movav(plusdm, p, k)), atr)
minusdi = divide(scalar_mul(100.0_dp, bt_movav(minusdm, p, k)), atr)
dx = divide(abs_l(sub(plusdi, minusdi)), add(plusdi, minusdi))
ax = scalar_mul(100.0_dp, bt_movav(dx, p, k))
if (present(adx)) adx = ax
if (present(adxr)) then
   adxr = add(ax, lag(ax, p))
   adxr%v(adxr%minperiod:) = adxr%v(adxr%minperiod:)/2.0_dp
end if
end subroutine bt_directional

!> Williams %R: -100 (highest high - close) / (highest high - lowest low)
function bt_williams_r(d, period) result(l)
type(data_feed), intent(in) :: d
integer, intent(in), optional :: period
type(line_t) :: l, h, lo, c
integer :: p
p = 14
if (present(period)) p = period
h = bt_highest(data_line(d, 'high'), p)
lo = bt_lowest(data_line(d, 'low'), p)
c = data_line(d, 'close')
l = divide(scalar_mul(-100.0_dp, sub(h, c)), sub(h, lo))
end function bt_williams_r

!> Williams' accumulation/distribution (WilliamsAD)
function bt_williams_ad(d) result(l)
type(data_feed), intent(in) :: d
type(line_t) :: l, c, pc, upday, downday, tl, th, zero, adup, addown
c = data_line(d, 'close')
pc = lag(c, 1)
zero = const_l(c, 0.0_dp)
upday = max_l(sub(c, pc), zero)
downday = max_l(sub(pc, c), zero)
tl = min_l(data_line(d, 'low'), pc)
th = max_l(data_line(d, 'high'), pc)
adup = if_l(upday, sub(c, tl), zero)
addown = if_l(downday, sub(c, th), zero)
l = bt_accum(add(adup, addown))
end function bt_williams_ad

!> the ultimate oscillator
function bt_ultimate(d, p1, p2, p3) result(l)
type(data_feed), intent(in) :: d
integer, intent(in), optional :: p1, p2, p3
type(line_t) :: l, bp, tr, pc, av7, av14, av28
integer :: q1, q2, q3
real(kind=dp) :: factor
q1 = 7; q2 = 14; q3 = 28
if (present(p1)) q1 = p1
if (present(p2)) q2 = p2
if (present(p3)) q3 = p3
pc = lag(data_line(d, 'close'), 1)
bp = sub(data_line(d, 'close'), min_l(data_line(d, 'low'), pc))
tr = bt_truerange(d)
av7 = divide(bt_sumn(bp, q1), bt_sumn(tr, q1))
av14 = divide(bt_sumn(bp, q2), bt_sumn(tr, q2))
av28 = divide(bt_sumn(bp, q3), bt_sumn(tr, q3))
factor = 100.0_dp/(4.0_dp + 2.0_dp + 1.0_dp)
l = add(add(scalar_mul(4.0_dp*factor, av7), scalar_mul(2.0_dp*factor, av14)), &
   scalar_mul(factor, av28))
end function bt_ultimate

!> TRIX: the percent change of a triple exponential smoothing; signal its EMA
subroutine bt_trix(a, trix, signal, period, sigperiod)
type(line_t), intent(in) :: a
type(line_t), intent(out) :: trix
type(line_t), intent(out), optional :: signal
integer, intent(in), optional :: period, sigperiod
type(line_t) :: e3
integer :: p, ps
p = 15; ps = 9
if (present(period)) p = period
if (present(sigperiod)) ps = sigperiod
e3 = bt_ema(bt_ema(bt_ema(a, p), p), p)
trix = scalar_mul(100.0_dp, scalar_add(divide(e3, lag(e3, 1)), -1.0_dp))
if (present(signal)) signal = bt_ema(trix, ps)
end subroutine bt_trix

!> the detrended price oscillator (DPO): value - the moving average period/2 + 1 ago
function bt_dpo(a, period, movav) result(l)
type(line_t), intent(in) :: a
integer, intent(in), optional :: period, movav
type(line_t) :: l
integer :: p, k, ago
p = 20; k = movav_simple
if (present(period)) p = period
if (present(movav)) k = movav
ago = floor(-real(p, dp)/2) + 1
l = sub(a, lag(bt_movav(a, p, k), -ago))
end function bt_dpo

!> the percent change over period bars (PercentChange): x / x(period ago) - 1
function bt_percent_change(a, period) result(l)
type(line_t), intent(in) :: a
integer, intent(in), optional :: period
type(line_t) :: l
integer :: p
p = 30
if (present(period)) p = period
l = scalar_add(divide(a, lag(a, p)), -1.0_dp)
end function bt_percent_change

!> the share of the last period values below the latest (PercentRank)
function bt_percent_rank(a, period) result(l)
type(line_t), intent(in) :: a
integer, intent(in), optional :: period
type(line_t) :: l
integer :: p, i
p = 50
if (present(period)) p = period
l%v = a%v
l%v = nan()
l%minperiod = a%minperiod + p - 1
do i = l%minperiod, size(a%v)
   l%v(i) = real(count(a%v(i - p + 1:i) < a%v(i)), dp)/p
end do
end function bt_percent_rank

!> the awesome oscillator: fast - slow moving averages of the median price
function bt_awesome(d, fast, slow, movav) result(l)
type(data_feed), intent(in) :: d
integer, intent(in), optional :: fast, slow, movav
type(line_t) :: l, med
integer :: f, s, k
f = 5; s = 34; k = movav_simple
if (present(fast)) f = fast
if (present(slow)) s = slow
if (present(movav)) k = movav
med = add(data_line(d, 'high'), data_line(d, 'low'))
med%v = med%v/2.0_dp
l = sub(bt_movav(med, f, k), bt_movav(med, s, k))
end function bt_awesome

!> the acceleration/deceleration oscillator: awesome - its moving average
function bt_accdec(d, period, movav) result(l)
type(data_feed), intent(in) :: d
integer, intent(in), optional :: period, movav
type(line_t) :: l, ao
integer :: p, k
p = 5; k = movav_simple
if (present(period)) p = period
if (present(movav)) k = movav
ao = bt_awesome(d)
l = sub(ao, bt_movav(ao, p, k))
end function bt_accdec

!> the vortex indicator: VI+ and VI-
subroutine bt_vortex(d, vi_plus, vi_minus, period)
type(data_feed), intent(in) :: d
type(line_t), intent(out) :: vi_plus, vi_minus
integer, intent(in), optional :: period
type(line_t) :: h, lo, c, vmp, vmm, tr
integer :: p
p = 14
if (present(period)) p = period
h = data_line(d, 'high')
lo = data_line(d, 'low')
c = data_line(d, 'close')
vmp = bt_sumn(abs_l(sub(h, lag(lo, 1))), p)
vmm = bt_sumn(abs_l(sub(lo, lag(h, 1))), p)
tr = bt_sumn(max_l(max_l(abs_l(sub(h, lo)), abs_l(sub(h, lag(c, 1)))), &
   abs_l(sub(lo, lag(c, 1)))), p)
vi_plus = divide(vmp, tr)
vi_minus = divide(vmm, tr)
end subroutine bt_vortex

end module bt_lines
