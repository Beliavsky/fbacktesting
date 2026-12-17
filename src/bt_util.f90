!> Utilities of fbacktesting, a Fortran translation of backtesting.py
!> (https://github.com/kernc/backtesting.py, Copyright (c) Zach Lûster, AGPL-3.0):
!> OHLC data, dates and times, rolling means as pandas computes them, and the
!> number formatting of Python.
module bt_util
use, intrinsic :: iso_fortran_env, only: int64, error_unit
use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_positive_inf, &
   ieee_negative_inf, ieee_is_nan, ieee_is_finite
implicit none
private
public :: dp, int64, nan, pos_inf, neg_inf, is_nan, is_finite, bt_error, bt_warn, ohlc_data, &
   read_ohlc_csv, make_ohlc, days_from_civil, civil_from_days, parse_datetime, format_datetime, &
   format_timedelta, py_repr, num_str, rolling_mean, sma, median, round_half_even, &
   nan_mean, nan_max, nan_min, nan_std, nan_var, quiet_warnings, warning_count, warnings_log, &
   clear_warnings, data_period, day_of_week

integer, parameter :: dp = kind(1.0d0)

!> OHLC price data (backtesting.py's DataFrame with columns Open, High, Low, Close
!> and Volume): the index is a datetime (seconds since 1970-01-01) if is_datetime,
!> otherwise a range of periods 0, 1, ...; extra columns can be added
type :: ohlc_data
   integer(int64), allocatable :: index(:)
   logical :: is_datetime = .false.
   real(kind=dp), allocatable :: open(:), high(:), low(:), close(:), volume(:)
   character(len=32), allocatable :: extra_names(:)
   real(kind=dp), allocatable :: extra(:, :)       !< (bars, columns)
contains
   procedure :: n => ohlc_n
   procedure :: column => ohlc_column
   procedure :: add_column => ohlc_add_column
   procedure :: slice => ohlc_slice
   procedure :: pip => ohlc_pip
end type ohlc_data

!> warnings (Python's warnings.warn) are written to standard error unless
!> quiet_warnings is set, and kept in warnings_log
logical, save :: quiet_warnings = .false.
integer, save :: warning_count = 0
character(len=256), allocatable, save :: warnings_log(:)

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

!> stop with an error (backtesting.py raises an exception)
subroutine bt_error(msg)
character(len=*), intent(in) :: msg
write (error_unit, '(a)') 'fbacktesting error: '//msg
error stop 1
end subroutine bt_error

!> a warning (UserWarning), written once for each distinct message (as Python's
!> default warning filter does for a message from one place)
subroutine bt_warn(msg)
character(len=*), intent(in) :: msg
character(len=256), allocatable :: tmp(:)
character(len=256) :: m
logical :: seen
if (.not. allocated(warnings_log)) allocate (warnings_log(0))
warning_count = warning_count + 1
m = msg
seen = any(warnings_log == m)
if (.not. seen .and. size(warnings_log) < 1000) then
   tmp = [character(len=256) :: warnings_log, m]
   call move_alloc(tmp, warnings_log)
end if
if (.not. quiet_warnings .and. .not. seen) write (error_unit, '(a)') 'UserWarning: '//msg
end subroutine bt_warn

subroutine clear_warnings()
warning_count = 0
if (allocated(warnings_log)) deallocate (warnings_log)
allocate (warnings_log(0))
end subroutine clear_warnings

! ---------------------------------------------------------------- dates

!> days since 1970-01-01 of a civil date (Howard Hinnant's algorithm)
pure integer(int64) function days_from_civil(y, m, d) result(days)
integer, intent(in) :: y, m, d
integer(int64) :: yy, era, yoe, doy, doe, mm
yy = y
if (m <= 2) yy = yy - 1
era = merge(yy, yy - 399, yy >= 0)/400
yoe = yy - era*400
mm = m
doy = (153*(mm + merge(-3, 9, mm > 2)) + 2)/5 + d - 1
doe = yoe*365 + yoe/4 - yoe/100 + doy
days = era*146097 + doe - 719468
end function days_from_civil

pure subroutine civil_from_days(days, y, m, d)
integer(int64), intent(in) :: days
integer, intent(out) :: y, m, d
integer(int64) :: z, era, doe, yoe, doy, mp
z = days + 719468
era = merge(z, z - 146096, z >= 0)/146097
doe = z - era*146097
yoe = (doe - doe/1460 + doe/36524 - doe/146096)/365
doy = doe - (365*yoe + yoe/4 - yoe/100)
mp = (5*doy + 2)/153
d = int(doy - (153*mp + 2)/5 + 1)
m = int(mp + merge(3, -9, mp < 10))
y = int(yoe + era*400)
if (m <= 2) y = y + 1
end subroutine civil_from_days

!> the day of the week of a time (seconds since 1970), Monday 0 to Sunday 6
pure integer function day_of_week(t)
integer(int64), intent(in) :: t
integer(int64) :: days
days = floor(real(t, dp)/86400)
day_of_week = int(modulo(days + 3, 7_int64))
end function day_of_week

!> seconds since 1970-01-01 of 'YYYY-MM-DD' or 'YYYY-MM-DD HH:MM[:SS]'
!> (or with a T); ok is false if the text is not a date
subroutine parse_datetime(text, t, ok)
character(len=*), intent(in) :: text
integer(int64), intent(out) :: t
logical, intent(out) :: ok
character(len=:), allocatable :: s
integer :: y, m, d, hh, mi, ss, ios
s = trim(adjustl(text))
t = 0
ok = .false.
if (len(s) < 10) return
if (s(5:5) /= '-' .or. s(8:8) /= '-') return
read (s(1:4), *, iostat=ios) y
if (ios /= 0) return
read (s(6:7), *, iostat=ios) m
if (ios /= 0) return
read (s(9:10), *, iostat=ios) d
if (ios /= 0) return
hh = 0; mi = 0; ss = 0
if (len(s) >= 16) then
   read (s(12:13), *, iostat=ios) hh
   if (ios /= 0) return
   read (s(15:16), *, iostat=ios) mi
   if (ios /= 0) return
   if (len(s) >= 19) then
      read (s(18:19), *, iostat=ios) ss
      if (ios /= 0) return
   end if
end if
t = days_from_civil(y, m, d)*86400 + hh*3600 + mi*60 + ss
ok = .true.
end subroutine parse_datetime

!> 'YYYY-MM-DD HH:MM:SS' (pandas' Timestamp)
function format_datetime(t) result(s)
integer(int64), intent(in) :: t
character(len=19) :: s
integer(int64) :: days, secs
integer :: y, m, d
days = floor(real(t, dp)/86400)
secs = t - days*86400
call civil_from_days(days, y, m, d)
write (s, '(i4.4,"-",i2.2,"-",i2.2," ",i2.2,":",i2.2,":",i2.2)') y, m, d, secs/3600, &
   mod(secs, 3600_int64)/60, mod(secs, 60_int64)
end function format_datetime

!> 'D days HH:MM:SS' (pandas' Timedelta) of a number of seconds
function format_timedelta(x) result(s)
real(kind=dp), intent(in) :: x
character(len=:), allocatable :: s
character(len=64) :: buf
integer(int64) :: t, days, secs
if (is_nan(x)) then
   s = 'NaT'
   return
end if
t = nint(x, int64)
days = floor(real(t, dp)/86400)
secs = t - days*86400
write (buf, '(i0," days ",i2.2,":",i2.2,":",i2.2)') days, secs/3600, mod(secs, 3600_int64)/60, &
   mod(secs, 60_int64)
s = trim(buf)
end function format_timedelta

!> the period of the data (backtesting.py's _data_period): the median difference
!> of the last 100 index values
real(kind=dp) function data_period(index) result(p)
integer(int64), intent(in) :: index(:)
integer :: n, k
real(kind=dp), allocatable :: d(:)
n = size(index)
k = max(1, n - 99)
if (n - k < 1) then
   p = nan()
   return
end if
d = real(index(k + 1:n) - index(k:n - 1), dp)
p = median(d)
end function data_period

! ---------------------------------------------------------------- data

integer function ohlc_n(self)
class(ohlc_data), intent(in) :: self
ohlc_n = 0
if (allocated(self%close)) ohlc_n = size(self%close)
end function ohlc_n

!> a column by name: Open, High, Low, Close, Volume or an extra column
function ohlc_column(self, name) result(v)
class(ohlc_data), intent(in) :: self
character(len=*), intent(in) :: name
real(kind=dp), allocatable :: v(:)
integer :: k
select case (name)
case ('Open'); v = self%open
case ('High'); v = self%high
case ('Low'); v = self%low
case ('Close'); v = self%close
case ('Volume'); v = self%volume
case default
   if (allocated(self%extra_names)) then
      do k = 1, size(self%extra_names)
         if (self%extra_names(k) == name) then
            v = self%extra(:, k)
            return
         end if
      end do
   end if
   call bt_error("Column '"//name//"' not in data")
end select
end function ohlc_column

subroutine ohlc_add_column(self, name, values)
class(ohlc_data), intent(inout) :: self
character(len=*), intent(in) :: name
real(kind=dp), intent(in) :: values(:)
real(kind=dp), allocatable :: tmp(:, :)
integer :: k
if (.not. allocated(self%extra_names)) then
   allocate (self%extra_names(0), self%extra(self%n(), 0))
end if
k = size(self%extra_names)
allocate (tmp(self%n(), k + 1))
tmp(:, 1:k) = self%extra
tmp(:, k + 1) = values
call move_alloc(tmp, self%extra)
self%extra_names = [character(len=32) :: self%extra_names, name]
end subroutine ohlc_add_column

!> the rows i1 to i2 (1-based) of the data (DataFrame.iloc)
function ohlc_slice(self, i1, i2) result(d)
class(ohlc_data), intent(in) :: self
integer, intent(in) :: i1, i2
type(ohlc_data) :: d
d%is_datetime = self%is_datetime
d%index = self%index(i1:i2)
d%open = self%open(i1:i2)
d%high = self%high(i1:i2)
d%low = self%low(i1:i2)
d%close = self%close(i1:i2)
d%volume = self%volume(i1:i2)
if (allocated(self%extra_names)) then
   d%extra_names = self%extra_names
   d%extra = self%extra(i1:i2, :)
end if
end function ohlc_slice

!> the smallest price change: 10 to the minus median number of decimals of the
!> closing prices as Python writes them (backtesting.py's _Data.pip)
real(kind=dp) function ohlc_pip(self) result(pip)
class(ohlc_data), intent(in) :: self
real(kind=dp), allocatable :: nd(:)
character(len=:), allocatable :: s
integer :: i, k
allocate (nd(self%n()))
do i = 1, self%n()
   s = py_repr(self%close(i))
   k = index(s, '.')
   if (k == 0) then
      nd(i) = 0
   else
      nd(i) = len(s) - k
   end if
end do
pip = 10.0_dp**(-median(nd))
end function ohlc_pip

!> OHLC data from arrays; without an index the index is a range of periods
function make_ohlc(open, high, low, close, volume, index, is_datetime) result(d)
real(kind=dp), intent(in) :: open(:), high(:), low(:), close(:)
real(kind=dp), intent(in), optional :: volume(:)
integer(int64), intent(in), optional :: index(:)
logical, intent(in), optional :: is_datetime
type(ohlc_data) :: d
integer :: i
d%open = open
d%high = high
d%low = low
d%close = close
if (present(volume)) then
   d%volume = volume
else
   allocate (d%volume(size(close)))
   d%volume = nan()
end if
if (present(index)) then
   d%index = index
   d%is_datetime = .true.
   if (present(is_datetime)) d%is_datetime = is_datetime
else
   d%index = [(int(i, int64), i=0, size(close) - 1)]
   d%is_datetime = .false.
end if
end function make_ohlc

!> OHLC data from a CSV file with a header row and the index (dates, times or
!> integers) in the first column (pandas.read_csv(index_col=0, parse_dates=True));
!> columns other than Open, High, Low, Close and Volume are extra columns
function read_ohlc_csv(path) result(d)
character(len=*), intent(in) :: path
type(ohlc_data) :: d
integer :: u, ios, n, ncol, i, k, nextra
character(len=4096) :: line
character(len=64), allocatable :: names(:), fields(:)
real(kind=dp), allocatable :: vals(:, :)
integer(int64), allocatable :: idx(:)
logical :: ok, first
open (newunit=u, file=path, status='old', action='read', iostat=ios)
if (ios /= 0) call bt_error('cannot open '//path)
read (u, '(a)') line
call split_csv(line, names)
ncol = size(names)
n = 0
do
   read (u, '(a)', iostat=ios) line
   if (ios /= 0) exit
   if (len_trim(line) > 0) n = n + 1
end do
rewind (u)
read (u, '(a)') line
allocate (vals(n, ncol - 1), idx(n))
first = .true.
d%is_datetime = .true.
i = 0
do
   read (u, '(a)', iostat=ios) line
   if (ios /= 0) exit
   if (len_trim(line) == 0) cycle
   i = i + 1
   call split_csv(line, fields)
   call parse_datetime(fields(1), idx(i), ok)
   if (.not. ok) then
      d%is_datetime = .false.
      read (fields(1), *, iostat=ios) idx(i)
      if (ios /= 0) idx(i) = i - 1
   end if
   do k = 2, ncol
      if (k > size(fields)) then
         vals(i, k - 1) = nan()
      else if (len_trim(fields(k)) == 0) then
         vals(i, k - 1) = nan()
      else
         read (fields(k), *, iostat=ios) vals(i, k - 1)
         if (ios /= 0) vals(i, k - 1) = nan()
      end if
   end do
end do
close (u)
d%index = idx
allocate (d%volume(n))
d%volume = nan()
nextra = 0
allocate (d%extra_names(0), d%extra(n, 0))
do k = 2, ncol
   select case (trim(names(k)))
   case ('Open'); d%open = vals(:, k - 1)
   case ('High'); d%high = vals(:, k - 1)
   case ('Low'); d%low = vals(:, k - 1)
   case ('Close'); d%close = vals(:, k - 1)
   case ('Volume'); d%volume = vals(:, k - 1)
   case default
      call d%add_column(trim(names(k)), vals(:, k - 1))
   end select
end do
if (.not. (allocated(d%open) .and. allocated(d%high) .and. allocated(d%low) .and. &
   allocated(d%close))) call bt_error("`data` must have columns 'Open', 'High', 'Low', 'Close'"// &
   ", and (optionally) 'Volume'")
contains
subroutine split_csv(text, parts)
character(len=*), intent(in) :: text
character(len=64), allocatable, intent(out) :: parts(:)
integer :: p, q
character(len=:), allocatable :: t
t = trim(text)
if (len(t) > 0) then
   if (t(len(t):len(t)) == achar(13)) t = t(:len(t) - 1)
end if
allocate (parts(0))
p = 1
do
   q = index(t(p:), ',')
   if (q == 0) then
      parts = [character(len=64) :: parts, t(p:)]
      exit
   end if
   parts = [character(len=64) :: parts, t(p:p + q - 2)]
   p = p + q
end do
end subroutine split_csv
end function read_ohlc_csv

! ---------------------------------------------------------------- numbers

!> Python's repr of a float: the shortest text that reads back as x
function py_repr(x) result(s)
real(kind=dp), intent(in) :: x
character(len=:), allocatable :: s
character(len=40) :: buf
character(len=:), allocatable :: digits, mant
real(kind=dp) :: y
integer :: p, e, k, ios, nd
if (is_nan(x)) then
   s = 'nan'
   return
end if
if (.not. is_finite(x)) then
   s = merge('inf ', '-inf', x > 0)
   s = trim(s)
   return
end if
if (x == 0) then
   s = merge('-0.0', '0.0 ', sign(1.0_dp, x) < 0)
   s = trim(s)
   return
end if
do p = 1, 17
   write (buf, '(es40.' // achar(48 + (p - 1)/10) // achar(48 + mod(p - 1, 10)) // 'e3)') x
   read (buf, *, iostat=ios) y
   if (y == x) exit
end do
buf = adjustl(buf)
k = index(buf, 'E')
mant = trim(buf(:k - 1))
read (buf(k + 1:), *) e
! digits without sign and point
digits = ''
do k = 1, len(mant)
   if (mant(k:k) >= '0' .and. mant(k:k) <= '9') digits = digits//mant(k:k)
end do
! drop trailing zeros
do while (len(digits) > 1 .and. digits(len(digits):len(digits)) == '0')
   digits = digits(:len(digits) - 1)
end do
nd = len(digits)
if (e >= -5 + 1 .and. e < 16) then
   if (e >= nd - 1) then
      s = digits//repeat('0', e - nd + 1)//'.0'
   else if (e >= 0) then
      s = digits(:e + 1)//'.'//digits(e + 2:)
   else
      s = '0.'//repeat('0', -e - 1)//digits
   end if
else
   if (nd > 1) then
      s = digits(1:1)//'.'//digits(2:)
   else
      s = digits
   end if
   write (buf, '(i0)') abs(e)
   if (abs(e) < 10) buf = '0'//trim(buf)
   s = s//'e'//merge('+', '-', e >= 0)//trim(buf)
end if
if (x < 0) s = '-'//s
end function py_repr

!> Python's str of a number: an integer if is_int, else the float's repr
function num_str(x, is_int) result(s)
real(kind=dp), intent(in) :: x
logical, intent(in), optional :: is_int
character(len=:), allocatable :: s
character(len=32) :: buf
logical :: integer_valued
integer_valued = .false.
if (present(is_int)) integer_valued = is_int
if (integer_valued) then
   write (buf, '(i0)') nint(x, int64)
   s = trim(buf)
else
   s = py_repr(x)
end if
end function num_str

integer function round_half_even(x) result(k)
real(kind=dp), intent(in) :: x
real(kind=dp) :: f
f = floor(x)
if (x - f > 0.5_dp) then
   k = int(f) + 1
else if (x - f < 0.5_dp) then
   k = int(f)
else if (mod(f, 2.0_dp) == 0) then
   k = int(f)
else
   k = int(f) + 1
end if
end function round_half_even

!> the median of the non-NaN values (NaN if none)
real(kind=dp) function median(x) result(m)
real(kind=dp), intent(in) :: x(:)
real(kind=dp), allocatable :: v(:)
integer :: n, i, j
real(kind=dp) :: t
v = pack(x, .not. is_nan(x))
n = size(v)
if (n == 0) then
   m = nan()
   return
end if
do i = 2, n
   t = v(i)
   j = i - 1
   do while (j >= 1)
      if (v(j) <= t) exit
      v(j + 1) = v(j)
      j = j - 1
   end do
   v(j + 1) = t
end do
if (mod(n, 2) == 1) then
   m = v((n + 1)/2)
else
   m = (v(n/2) + v(n/2 + 1))/2
end if
end function median

real(kind=dp) function nan_mean(x) result(m)
real(kind=dp), intent(in) :: x(:)
integer :: n
n = count(.not. is_nan(x))
if (n == 0) then
   m = nan()
else
   m = sum(x, mask=.not. is_nan(x))/n
end if
end function nan_mean

real(kind=dp) function nan_max(x) result(m)
real(kind=dp), intent(in) :: x(:)
if (count(.not. is_nan(x)) == 0) then
   m = nan()
else
   m = maxval(x, mask=.not. is_nan(x))
end if
end function nan_max

real(kind=dp) function nan_min(x) result(m)
real(kind=dp), intent(in) :: x(:)
if (count(.not. is_nan(x)) == 0) then
   m = nan()
else
   m = minval(x, mask=.not. is_nan(x))
end if
end function nan_min

!> the variance of the non-NaN values with ddof (1 by default), as pandas
real(kind=dp) function nan_var(x, ddof) result(v)
real(kind=dp), intent(in) :: x(:)
integer, intent(in), optional :: ddof
integer :: n, dd
real(kind=dp) :: m
dd = 1
if (present(ddof)) dd = ddof
n = count(.not. is_nan(x))
if (n - dd <= 0) then
   v = nan()
   return
end if
m = sum(x, mask=.not. is_nan(x))/n
v = sum((x - m)**2, mask=.not. is_nan(x))/(n - dd)
end function nan_var

real(kind=dp) function nan_std(x, ddof) result(s)
real(kind=dp), intent(in) :: x(:)
integer, intent(in), optional :: ddof
s = sqrt(nan_var(x, ddof))
end function nan_std

!> the rolling mean over n values (pandas' rolling(n).mean(), with its
!> compensated running sums, so results agree to the last bit)
function rolling_mean(x, n, min_periods) result(r)
real(kind=dp), intent(in) :: x(:)
integer, intent(in) :: n
integer, intent(in), optional :: min_periods
real(kind=dp) :: r(size(x))
integer :: i, j, s, e, s_prev, e_prev, nobs, neg_ct, ncons, minp
real(kind=dp) :: sum_x, comp_add, comp_rem, prev, res
minp = n
if (present(min_periods)) minp = min_periods
s_prev = 1; e_prev = 0
nobs = 0; neg_ct = 0; ncons = 0
sum_x = 0; comp_add = 0; comp_rem = 0; prev = nan()
do i = 1, size(x)
   s = max(1, i - n + 1)
   e = i
   if (i == 1 .or. s > e_prev) then
      sum_x = 0; comp_add = 0; comp_rem = 0; nobs = 0; neg_ct = 0; ncons = 0; prev = nan()
      do j = s, e
         call add_mean(x(j))
      end do
   else
      do j = s_prev, s - 1
         call remove_mean(x(j))
      end do
      do j = e_prev + 1, e
         call add_mean(x(j))
      end do
   end if
   if (nobs >= minp .and. nobs > 0) then
      res = sum_x/nobs
      if (ncons >= nobs) then
         res = prev
      else if (neg_ct == 0 .and. res < 0) then
         res = 0
      else if (neg_ct == nobs .and. res > 0) then
         res = 0
      end if
   else
      res = nan()
   end if
   r(i) = res
   s_prev = s
   e_prev = e
end do
contains
subroutine add_mean(val)
real(kind=dp), intent(in) :: val
real(kind=dp) :: y, t
if (is_nan(val)) return
nobs = nobs + 1
y = val - comp_add
t = sum_x + y
comp_add = t - sum_x - y
sum_x = t
if (sign(1.0_dp, val) < 0) neg_ct = neg_ct + 1
if (val == prev) then
   ncons = ncons + 1
else
   ncons = 1
end if
prev = val
end subroutine add_mean
subroutine remove_mean(val)
real(kind=dp), intent(in) :: val
real(kind=dp) :: y, t
if (is_nan(val)) return
nobs = nobs - 1
y = -val - comp_rem
t = sum_x + y
comp_rem = t - sum_x - y
sum_x = t
if (sign(1.0_dp, val) < 0) neg_ct = neg_ct - 1
end subroutine remove_mean
end function rolling_mean

!> the n-period simple moving average (backtesting.test.SMA)
function sma(x, n) result(r)
real(kind=dp), intent(in) :: x(:)
integer, intent(in) :: n
real(kind=dp) :: r(size(x))
r = rolling_mean(x, n)
end function sma

end module bt_util
