!> The backtesting engine of fbacktesting (backtesting.py's backtesting module):
!> orders, trades, the broker, the abstract strategy and the backtest.
!>
!> Orders and trades are kept by the broker and referred to by integer ids, where
!> backtesting.py refers to objects. A strategy extends strategy_t, defining
!> init (declare indicators with I) and next (trade with buy, sell, the position
!> and trade procedures), and set_param for its parameters.
module bt_core
use bt_util
use bt_stats
implicit none
private
public :: full_equity, order_t, trade_t, broker_t, strategy_t, indicator_t, backtest_t, &
   new_backtest, param_t, param, commission_fn, strategy_indicator_warmup, default_set_param

!> the default order size: all available liquidity (1 - machine epsilon)
real(kind=dp), parameter :: full_equity = 1 - epsilon(1.0_dp)

!> an order (backtesting.py's Order); prices of 0 mean none (None)
type :: order_t
   integer :: id = 0
   real(kind=dp) :: size = 0, limit = 0, stop = 0, sl = 0, tp = 0
   integer :: parent_trade = 0          !< the trade of a contingent or closing order
   character(len=32) :: tag = ''
   logical :: has_tag = .false.
contains
   procedure :: is_long => order_is_long
   procedure :: is_short => order_is_short
end type order_t

!> a trade (backtesting.py's Trade); exit_price 0 and exit_bar -1 while active;
!> bars count from 0, as in backtesting.py
type :: trade_t
   integer :: id = 0
   real(kind=dp) :: size = 0, entry_price = 0, exit_price = 0, commissions = 0
   integer :: entry_bar = 0, exit_bar = -1
   integer :: sl_order = 0, tp_order = 0
   character(len=32) :: tag = ''
   logical :: has_tag = .false.
contains
   procedure :: is_long => trade_is_long
   procedure :: is_short => trade_is_short
end type trade_t

abstract interface
   !> a commission in cash of an order of size (negative if short) at price
   real(kind=dp) function commission_fn(size, price)
      import :: dp
      real(kind=dp), intent(in) :: size, price
   end function commission_fn
end interface

!> the broker (backtesting.py's _Broker)
type :: broker_t
   type(ohlc_data), pointer :: data => null()
   integer :: n = 0                     !< bars revealed (len(data))
   integer :: i = 0                     !< the current bar, from 0
   real(kind=dp) :: cash = 0, spread = 0, leverage = 1
   real(kind=dp) :: commission_fixed = 0, commission_relative = 0
   procedure(commission_fn), pointer, nopass :: commission_user => null()
   logical :: trade_on_close = .false., hedging = .false., exclusive_orders = .false.
   real(kind=dp), allocatable :: equity_log(:)
   type(order_t), allocatable :: opool(:)
   type(trade_t), allocatable :: tpool(:)
   integer :: n_orders_made = 0, n_trades_made = 0
   integer, allocatable :: orders(:), trades(:), closed(:)   !< ids
contains
   procedure :: commission => broker_commission
   procedure :: new_order => broker_new_order
   procedure :: last_price => broker_last_price
   procedure :: adjusted_price => broker_adjusted_price
   procedure :: equity => broker_equity
   procedure :: margin_available => broker_margin_available
   procedure :: position_size => broker_position_size
   procedure :: position_unrealized_pl => broker_position_unrealized_pl
   procedure :: position_initial_value => broker_position_initial_value
   procedure :: next => broker_next
   procedure :: process_orders => broker_process_orders
   procedure :: reduce_trade => broker_reduce_trade
   procedure :: close_trade => broker_close_trade
   procedure :: open_trade => broker_open_trade
   procedure :: cancel_order => broker_cancel_order
   procedure :: trade_close => broker_trade_close
   procedure :: set_contingent => broker_set_contingent
   procedure :: trade_pl => broker_trade_pl
   procedure :: trade_pl_pct => broker_trade_pl_pct
   procedure :: trade_value => broker_trade_value
   procedure :: trade_sl => broker_trade_sl
   procedure :: trade_tp => broker_trade_tp
   procedure :: is_contingent => broker_is_contingent
   procedure :: in_orders => broker_in_orders
   procedure :: in_trades => broker_in_trades
end type broker_t

!> a strategy parameter (a keyword argument of run): an integer if is_int
type :: param_t
   character(len=32) :: name = ''
   real(kind=dp) :: value = 0
   logical :: is_int = .false.
end type param_t

interface param
   module procedure param_real, param_int
end interface param

!> a trading strategy (backtesting.py's Strategy): extend it and define init,
!> next and, if it has parameters, set_param. In next, the current bar is n (1-based)
!> of data and of each indicator: look only at values up to n.
type, abstract :: strategy_t
   type(broker_t) :: broker
   type(ohlc_data), pointer :: data => null()
   type(indicator_t), allocatable :: indicators(:)
   integer :: n = 0                     !< the bars revealed (len(self.data))
   type(param_t), allocatable :: params(:)
contains
   procedure(strategy_proc), deferred :: init
   procedure(strategy_proc), deferred :: next
   procedure :: set_param => default_set_param
   procedure :: class_name => strategy_class_name
   procedure :: to_str => strategy_to_str
   generic :: I => I_1d, I_2d
   procedure :: I_1d => strategy_I_1d
   procedure :: I_2d => strategy_I_2d
   procedure :: ind => strategy_ind
   procedure :: crossover => strategy_crossover
   procedure :: buy => strategy_buy
   procedure :: sell => strategy_sell
   procedure :: equity => strategy_equity
   procedure :: position_size => strategy_position_size
   procedure :: position_pl => strategy_position_pl
   procedure :: position_pl_pct => strategy_position_pl_pct
   procedure :: position_is_long => strategy_position_is_long
   procedure :: position_is_short => strategy_position_is_short
   procedure :: position_close => strategy_position_close
   procedure :: orders => strategy_orders
   procedure :: trades => strategy_trades
   procedure :: closed_trades => strategy_closed_trades
   procedure :: order => strategy_order
   procedure :: trade => strategy_trade
   procedure :: cancel => strategy_cancel
   procedure :: is_contingent => strategy_is_contingent
   procedure :: trade_close => strategy_trade_close
   procedure :: set_sl => strategy_set_sl
   procedure :: set_tp => strategy_set_tp
   procedure :: trade_sl => strategy_trade_sl
   procedure :: trade_tp => strategy_trade_tp
   procedure :: trade_pl => strategy_trade_pl
   procedure :: trade_pl_pct => strategy_trade_pl_pct
   procedure :: trade_value => strategy_trade_value
   procedure :: open => strategy_open
   procedure :: high => strategy_high
   procedure :: low => strategy_low
   procedure :: close => strategy_close
   procedure :: volume => strategy_volume
   procedure :: time => strategy_time
end type strategy_t

abstract interface
   subroutine strategy_proc(self)
      import :: strategy_t
      class(strategy_t), intent(inout) :: self
   end subroutine strategy_proc
end interface

!> a backtest of a strategy on data (backtesting.py's Backtest)
type :: backtest_t
   type(ohlc_data) :: data
   class(strategy_t), allocatable :: strategy     !< the strategy as declared
   real(kind=dp) :: cash = 10000, spread = 0, margin = 1
   real(kind=dp) :: commission_fixed = 0, commission_relative = 0
   procedure(commission_fn), pointer, nopass :: commission_user => null()
   logical :: trade_on_close = .false., hedging = .false., exclusive_orders = .false.
   logical :: finalize_trades = .false.
   real(kind=dp) :: fractional_unit = 0     !< if > 0, lib's FractionalBacktest
contains
   procedure :: run => backtest_run
end type backtest_t

contains

! ---------------------------------------------------------------- params

type(param_t) function param_real(name, value) result(p)
character(len=*), intent(in) :: name
real(kind=dp), intent(in) :: value
p%name = name
p%value = value
p%is_int = .false.
end function param_real

type(param_t) function param_int(name, value) result(p)
character(len=*), intent(in) :: name
integer, intent(in) :: value
p%name = name
p%value = value
p%is_int = .true.
end function param_int

! ---------------------------------------------------------------- order, trade

logical function order_is_long(self)
class(order_t), intent(in) :: self
order_is_long = self%size > 0
end function order_is_long

logical function order_is_short(self)
class(order_t), intent(in) :: self
order_is_short = self%size < 0
end function order_is_short

logical function trade_is_long(self)
class(trade_t), intent(in) :: self
trade_is_long = self%size > 0
end function trade_is_long

logical function trade_is_short(self)
class(trade_t), intent(in) :: self
trade_is_short = .not. self%size > 0
end function trade_is_short

! ---------------------------------------------------------------- lists

subroutine list_insert(list, pos, id)
integer, allocatable, intent(inout) :: list(:)
integer, intent(in) :: pos, id      !< pos from 0, as list.insert
integer :: p
p = min(max(pos, 0), size(list))
list = [list(1:p), id, list(p + 1:)]
end subroutine list_insert

subroutine list_remove(list, id)
integer, allocatable, intent(inout) :: list(:)
integer, intent(in) :: id
integer :: k
k = findloc(list, id, dim=1)
if (k == 0) call bt_error('list.remove(x): x not in list')
list = [list(1:k - 1), list(k + 1:)]
end subroutine list_remove

! ---------------------------------------------------------------- broker

real(kind=dp) function broker_commission(self, size, price) result(c)
class(broker_t), intent(in) :: self
real(kind=dp), intent(in) :: size, price
if (associated(self%commission_user)) then
   c = self%commission_user(size, price)
else
   c = self%commission_fixed + abs(size)*price*self%commission_relative
end if
end function broker_commission

real(kind=dp) function broker_last_price(self) result(p)
class(broker_t), intent(in) :: self
p = self%data%close(self%n)
end function broker_last_price

!> the price adjusted for the spread (higher for long, lower for short); a price
!> of 0 means the last price
real(kind=dp) function broker_adjusted_price(self, size, price) result(p)
class(broker_t), intent(in) :: self
real(kind=dp), intent(in) :: size
real(kind=dp), intent(in), optional :: price
p = self%last_price()
if (present(price)) then
   if (price /= 0) p = price
end if
p = p*(1 + sign(self%spread, size))
end function broker_adjusted_price

real(kind=dp) function broker_position_size(self) result(s)
class(broker_t), intent(in) :: self
integer :: k
s = 0
do k = 1, size(self%trades)
   s = s + aint(self%tpool(self%trades(k))%size)
end do
end function broker_position_size

real(kind=dp) function broker_position_initial_value(self) result(v)
class(broker_t), intent(in) :: self
integer :: k
v = 0
do k = 1, size(self%trades)
   associate (t => self%tpool(self%trades(k)))
      v = v + abs(t%size)*t%entry_price
   end associate
end do
end function broker_position_initial_value

real(kind=dp) function broker_position_unrealized_pl(self) result(pl)
class(broker_t), intent(in) :: self
integer :: k
real(kind=dp) :: s
s = 0
do k = 1, size(self%trades)
   associate (t => self%tpool(self%trades(k)))
      s = s + t%size*t%entry_price
   end associate
end do
pl = self%last_price()*self%position_size() - s
end function broker_position_unrealized_pl

real(kind=dp) function broker_equity(self) result(e)
class(broker_t), intent(in) :: self
e = self%cash + self%position_unrealized_pl()
end function broker_equity

real(kind=dp) function broker_margin_available(self) result(m)
class(broker_t), intent(in) :: self
real(kind=dp) :: used
integer :: k
used = 0
do k = 1, size(self%trades)
   used = used + self%trade_value(self%trades(k))/self%leverage
end do
m = max(0.0_dp, self%equity() - used)
end function broker_margin_available

logical function broker_in_orders(self, id)
class(broker_t), intent(in) :: self
integer, intent(in) :: id
broker_in_orders = id > 0 .and. any(self%orders == id)
end function broker_in_orders

logical function broker_in_trades(self, id)
class(broker_t), intent(in) :: self
integer, intent(in) :: id
broker_in_trades = id > 0 .and. any(self%trades == id)
end function broker_in_trades

logical function broker_is_contingent(self, id)
class(broker_t), intent(in) :: self
integer, intent(in) :: id
integer :: p
broker_is_contingent = .false.
p = self%opool(id)%parent_trade
if (p == 0) return
broker_is_contingent = self%tpool(p)%sl_order == id .or. self%tpool(p)%tp_order == id
end function broker_is_contingent

real(kind=dp) function trade_price(self, id) result(p)
class(broker_t), intent(in) :: self
integer, intent(in) :: id
p = self%tpool(id)%exit_price
if (p == 0) p = self%last_price()
end function trade_price

real(kind=dp) function broker_trade_pl(self, id) result(pl)
class(broker_t), intent(in) :: self
integer, intent(in) :: id
associate (t => self%tpool(id))
   pl = t%size*(trade_price(self, id) - t%entry_price) - t%commissions
end associate
end function broker_trade_pl

real(kind=dp) function broker_trade_pl_pct(self, id) result(r)
class(broker_t), intent(in) :: self
integer, intent(in) :: id
associate (t => self%tpool(id))
   r = sign(1.0_dp, t%size)*(trade_price(self, id)/t%entry_price - 1) - &
      t%commissions/(abs(t%size)*t%entry_price)
end associate
end function broker_trade_pl_pct

real(kind=dp) function broker_trade_value(self, id) result(v)
class(broker_t), intent(in) :: self
integer, intent(in) :: id
v = abs(self%tpool(id)%size)*trade_price(self, id)
end function broker_trade_value

!> the stop-loss price of a trade (NaN if none)
real(kind=dp) function broker_trade_sl(self, id) result(p)
class(broker_t), intent(in) :: self
integer, intent(in) :: id
p = nan()
if (self%tpool(id)%sl_order > 0) then
   p = self%opool(self%tpool(id)%sl_order)%stop
   if (p == 0) p = nan()
end if
end function broker_trade_sl

real(kind=dp) function broker_trade_tp(self, id) result(p)
class(broker_t), intent(in) :: self
integer, intent(in) :: id
p = nan()
if (self%tpool(id)%tp_order > 0) then
   p = self%opool(self%tpool(id)%tp_order)%limit
   if (p == 0) p = nan()
end if
end function broker_trade_tp

integer function new_order_id(self, o) result(id)
class(broker_t), intent(inout) :: self
type(order_t), intent(in) :: o
type(order_t), allocatable :: tmp(:)
self%n_orders_made = self%n_orders_made + 1
id = self%n_orders_made
if (id > size(self%opool)) then
   allocate (tmp(max(16, 2*size(self%opool))))
   tmp(1:size(self%opool)) = self%opool
   call move_alloc(tmp, self%opool)
end if
self%opool(id) = o
self%opool(id)%id = id
end function new_order_id

integer function new_trade_id(self, t) result(id)
class(broker_t), intent(inout) :: self
type(trade_t), intent(in) :: t
type(trade_t), allocatable :: tmp(:)
self%n_trades_made = self%n_trades_made + 1
id = self%n_trades_made
if (id > size(self%tpool)) then
   allocate (tmp(max(16, 2*size(self%tpool))))
   tmp(1:size(self%tpool)) = self%tpool
   call move_alloc(tmp, self%tpool)
end if
self%tpool(id) = t
self%tpool(id)%id = id
end function new_trade_id

!> a new order of size (negative for short); prices of 0 mean none; trade is the
!> trade of a contingent (SL/TP) order
integer function broker_new_order(self, size, limit, stop, sl, tp, tag, has_tag, trade) result(id)
class(broker_t), intent(inout) :: self
real(kind=dp), intent(in) :: size, limit, stop, sl, tp
character(len=*), intent(in) :: tag
logical, intent(in) :: has_tag
integer, intent(in) :: trade
type(order_t) :: o
real(kind=dp) :: adjusted, price, lo, hi
integer :: k, pos
integer, allocatable :: snapshot(:)
character(len=200) :: msg
if (size == 0) call bt_error('order size must not be 0')
adjusted = self%adjusted_price(size)
price = adjusted
if (stop /= 0) price = stop
if (limit /= 0) price = limit
if (size > 0) then
   lo = merge(sl, neg_inf(), sl /= 0)
   hi = merge(tp, pos_inf(), tp /= 0)
   if (.not. (lo < price .and. price < hi)) then
      write (msg, '(a,g0,a,g0,a,g0,a)') 'Long orders require: SL (', sl, ') < LIMIT (', price, &
         ') < TP (', tp, ')'
      call bt_error(trim(msg))
   end if
else
   lo = merge(tp, neg_inf(), tp /= 0)
   hi = merge(sl, pos_inf(), sl /= 0)
   if (.not. (lo < price .and. price < hi)) then
      write (msg, '(a,g0,a,g0,a,g0,a)') 'Short orders require: TP (', tp, ') < LIMIT (', price, &
         ') < SL (', sl, ')'
      call bt_error(trim(msg))
   end if
end if
o%size = size
o%limit = limit
o%stop = stop
o%sl = sl
o%tp = tp
o%parent_trade = trade
o%tag = tag
o%has_tag = has_tag
id = new_order_id(self, o)
if (trade == 0 .and. self%exclusive_orders) then
   ! Python cancels while iterating over the list it removes from, so it
   ! skips the order after each one canceled
   k = 1
   do while (k <= size_of(self%orders))
      if (.not. self%is_contingent(self%orders(k))) then
         call self%cancel_order(self%orders(k))
      end if
      k = k + 1
   end do
   snapshot = self%trades
   do k = 1, size_of(snapshot)
      call self%trade_close(snapshot(k), 1.0_dp)
   end do
end if
pos = size_of(self%orders)
if (trade /= 0 .and. stop /= 0) pos = 0
call list_insert(self%orders, pos, id)
contains
integer function size_of(a)
integer, intent(in) :: a(:)
size_of = ubound(a, 1)
end function size_of
end function broker_new_order

subroutine broker_cancel_order(self, id)
class(broker_t), intent(inout) :: self
integer, intent(in) :: id
integer :: p
call list_remove(self%orders, id)
p = self%opool(id)%parent_trade
if (p > 0) then
   if (self%tpool(p)%sl_order == id) then
      self%tpool(p)%sl_order = 0
   else if (self%tpool(p)%tp_order == id) then
      self%tpool(p)%tp_order = 0
   end if
end if
end subroutine broker_cancel_order

!> place an order closing portion of a trade at the next market price
subroutine broker_trade_close(self, id, portion)
class(broker_t), intent(inout) :: self
integer, intent(in) :: id
real(kind=dp), intent(in) :: portion
type(order_t) :: o
real(kind=dp) :: size
integer :: oid
if (.not. (0 < portion .and. portion <= 1)) call bt_error('portion must be a fraction between 0 and 1')
associate (t => self%tpool(id))
   size = sign(real(max(1, round_half_even(abs(t%size)*portion)), dp), -t%size)
   o%size = size
   o%parent_trade = id
   o%tag = t%tag
   o%has_tag = t%has_tag
end associate
oid = new_order_id(self, o)
call list_insert(self%orders, 0, oid)
end subroutine broker_trade_close

!> set (price > 0) or cancel (price 0 or NaN) the stop-loss (sl) or take-profit
!> (tp) order of a trade
subroutine broker_set_contingent(self, id, kind, price)
class(broker_t), intent(inout) :: self
integer, intent(in) :: id
character(len=2), intent(in) :: kind
real(kind=dp), intent(in) :: price
integer :: o
real(kind=dp) :: p
p = price
if (is_nan(p)) p = 0
if (.not. (p == 0 .or. (0 < p .and. p < pos_inf()))) &
   call bt_error('Make sure 0 < price < inf!')
if (kind == 'sl') then
   o = self%tpool(id)%sl_order
else
   o = self%tpool(id)%tp_order
end if
if (o > 0) call self%cancel_order(o)
if (p /= 0) then
   if (kind == 'sl') then
      o = self%new_order(-self%tpool(id)%size, 0.0_dp, p, 0.0_dp, 0.0_dp, self%tpool(id)%tag, &
         self%tpool(id)%has_tag, id)
      self%tpool(id)%sl_order = o
   else
      o = self%new_order(-self%tpool(id)%size, p, 0.0_dp, 0.0_dp, 0.0_dp, self%tpool(id)%tag, &
         self%tpool(id)%has_tag, id)
      self%tpool(id)%tp_order = o
   end if
end if
end subroutine broker_set_contingent

!> the broker's step on a new bar: process orders and record equity; out_of_money
!> is set when equity falls to 0 (and the backtest stops)
subroutine broker_next(self, out_of_money)
class(broker_t), intent(inout) :: self
logical, intent(out) :: out_of_money
real(kind=dp) :: e
integer :: k
integer :: i
out_of_money = .false.
self%i = self%n - 1
i = self%i
call self%process_orders()
e = self%equity()
self%equity_log(i + 1) = e
if (e <= 0) then
   ! Python closes trades while iterating over the list it removes them from
   k = 1
   do while (k <= size(self%trades))
      call self%close_trade(self%trades(k), self%last_price(), i)
      k = k + 1
   end do
   self%cash = 0
   self%equity_log(i + 1:) = 0
   out_of_money = .true.
end if
end subroutine broker_next

recursive subroutine broker_process_orders(self)
class(broker_t), intent(inout) :: self
real(kind=dp) :: open, high, low, stop_price, price, prev_close, osize, prev_size, adjusted, &
   adjusted_plus_commission, lo_sl, hi_sl
integer, allocatable :: snapshot(:), tsnap(:)
integer :: k, oid, tid, time_index, need_size, kt
logical :: reprocess, is_stop_hit, is_limit_hit, before_stop, is_market, contingent
character(len=200) :: msg
associate (d => self%data, n => self%n)
   open = d%open(n)
   high = d%high(n)
   low = d%low(n)
end associate
reprocess = .false.
snapshot = self%orders
do k = 1, size(snapshot)
   oid = snapshot(k)
   if (.not. self%in_orders(oid)) cycle
   stop_price = self%opool(oid)%stop
   if (stop_price /= 0) then
      if (self%opool(oid)%is_long()) then
         is_stop_hit = high >= stop_price
      else
         is_stop_hit = low <= stop_price
      end if
      if (.not. is_stop_hit) cycle
      self%opool(oid)%stop = 0
   end if
   contingent = self%is_contingent(oid)
   associate (o => self%opool(oid))
      if (o%limit /= 0) then
         if (o%is_long()) then
            is_limit_hit = low <= o%limit
            before_stop = is_limit_hit .and. o%limit <= merge(stop_price, neg_inf(), stop_price /= 0)
         else
            is_limit_hit = high >= o%limit
            before_stop = is_limit_hit .and. o%limit >= merge(stop_price, pos_inf(), stop_price /= 0)
         end if
         if (.not. is_limit_hit .or. before_stop) cycle
         if (o%is_long()) then
            price = min(merge(stop_price, open, stop_price /= 0), o%limit)
         else
            price = max(merge(stop_price, open, stop_price /= 0), o%limit)
         end if
      else
         prev_close = self%data%close(self%n - 1)
         price = open
         if (self%trade_on_close .and. .not. contingent) price = prev_close
         if (stop_price /= 0) then
            if (o%is_long()) then
               price = max(price, stop_price)
            else
               price = min(price, stop_price)
            end if
         end if
      end if
      is_market = o%limit == 0 .and. stop_price == 0
   end associate
   time_index = self%i
   if (is_market .and. self%trade_on_close .and. .not. contingent) time_index = self%i - 1

   ! an SL/TP order or a trade.close() order closes (part of) its trade
   tid = self%opool(oid)%parent_trade
   if (tid > 0) then
      prev_size = self%tpool(tid)%size
      osize = sign(min(abs(prev_size), abs(self%opool(oid)%size)), self%opool(oid)%size)
      if (self%in_trades(tid)) then
         call self%reduce_trade(tid, price, osize, time_index)
         if (self%tpool(tid)%sl_order == oid) then
            ! restore the SL of the trade for the trades table
            self%opool(oid)%stop = stop_price
         end if
      end if
      if (oid == self%tpool(tid)%sl_order .or. oid == self%tpool(tid)%tp_order) then
         continue
      else
         call list_remove(self%orders, oid)
      end if
      cycle
   end if

   ! a stand-alone order
   adjusted = self%adjusted_price(self%opool(oid)%size, price)
   adjusted_plus_commission = adjusted + self%commission(self%opool(oid)%size, price)/ &
      abs(self%opool(oid)%size)
   osize = self%opool(oid)%size
   if (-1 < osize .and. osize < 1) then
      osize = sign(real(floor(self%margin_available()*self%leverage*abs(osize)/ &
         adjusted_plus_commission, int64), dp), osize)
      if (osize == 0) then
         write (msg, '(a,i0,a,f0.2,a,f0.2,a)') 'time=', self%i, &
            ': Broker canceled the relative-sized order due to insufficient margin (equity=', &
            self%equity(), ', margin_available=', self%margin_available(), ').'
         call bt_warn(trim(msg))
         call list_remove(self%orders, oid)
         cycle
      end if
   end if
   need_size = nint(osize)

   if (.not. self%hedging) then
      ! close or reduce opposite trades, first in first out
      tsnap = self%trades
      do kt = 1, size(tsnap)
         tid = tsnap(kt)
         if (self%tpool(tid)%is_long() .eqv. self%opool(oid)%is_long()) cycle
         if (abs(need_size) >= abs(self%tpool(tid)%size)) then
            call self%close_trade(tid, price, time_index)
            need_size = need_size + nint(self%tpool(tid)%size)
         else
            call self%reduce_trade(tid, price, real(need_size, dp), time_index)
            need_size = 0
         end if
         if (need_size == 0) exit
      end do
   end if

   if (abs(need_size)*adjusted_plus_commission > self%margin_available()*self%leverage) then
      write (msg, '(a,i0,a,f0.2,a,f0.2,a)') 'time=', self%i, &
         ': Broker canceled the order due to insufficient margin (equity=', self%equity(), &
         ', margin_available=', self%margin_available(), ').'
      call bt_warn(trim(msg))
      call list_remove(self%orders, oid)
      cycle
   end if

   if (need_size /= 0) then
      associate (o => self%opool(oid))
         call self%open_trade(adjusted, real(need_size, dp), o%sl, o%tp, time_index, o%tag, &
            o%has_tag)
      end associate
      associate (o => self%opool(oid))
         if (o%sl /= 0 .or. o%tp /= 0) then
            lo_sl = merge(o%sl, neg_inf(), o%sl /= 0)
            hi_sl = merge(o%sl, pos_inf(), o%sl /= 0)
            if (is_market) then
               reprocess = .true.
            else if (stop_price /= 0 .and. o%limit == 0 .and. o%tp /= 0 .and. &
               ((o%is_long() .and. o%tp <= high .and. lo_sl < low) .or. &
               (o%is_short() .and. o%tp >= low .and. hi_sl > high))) then
               reprocess = .true.
            else if ((low <= lo_sl .and. lo_sl <= high) .or. &
               (low <= merge(o%tp, neg_inf(), o%tp /= 0) .and. &
               merge(o%tp, neg_inf(), o%tp /= 0) <= high)) then
               call bt_warn('('//index_str(self%data, self%n)//') A contingent SL/TP order would '// &
                  'execute in the same bar its parent stop/limit order was turned into a trade. '// &
                  'Since we can''t assert the precise intra-candle price movement, the affected '// &
                  'SL/TP order will instead be executed on the next (matching) price/bar, making '// &
                  'the result (of this trade) somewhat dubious. See '// &
                  'https://github.com/kernc/backtesting.py/issues/119')
            end if
         end if
      end associate
   end if
   call list_remove(self%orders, oid)
end do
if (reprocess) call self%process_orders()
end subroutine broker_process_orders

function index_str(d, n) result(s)
type(ohlc_data), intent(in) :: d
integer, intent(in) :: n
character(len=:), allocatable :: s
character(len=24) :: buf
if (d%is_datetime) then
   s = format_datetime(d%index(n))
else
   write (buf, '(i0)') d%index(n)
   s = trim(buf)
end if
end function index_str

subroutine broker_reduce_trade(self, id, price, size, time_index)
class(broker_t), intent(inout) :: self
integer, intent(in) :: id, time_index
real(kind=dp), intent(in) :: price, size
real(kind=dp) :: size_left
integer :: close_id
type(trade_t) :: c
size_left = self%tpool(id)%size + size
if (size_left == 0) then
   close_id = id
else
   self%tpool(id)%size = size_left
   if (self%tpool(id)%sl_order > 0) self%opool(self%tpool(id)%sl_order)%size = -size_left
   if (self%tpool(id)%tp_order > 0) self%opool(self%tpool(id)%tp_order)%size = -size_left
   ! close a reduced copy of the trade
   c = self%tpool(id)
   c%size = -size
   c%sl_order = 0
   c%tp_order = 0
   close_id = new_trade_id(self, c)
   self%trades = [self%trades, close_id]
end if
call self%close_trade(close_id, price, time_index)
end subroutine broker_reduce_trade

subroutine broker_close_trade(self, id, price, time_index)
class(broker_t), intent(inout) :: self
integer, intent(in) :: id, time_index
real(kind=dp), intent(in) :: price
real(kind=dp) :: commission, open_commission
call list_remove(self%trades, id)
if (self%tpool(id)%sl_order > 0) call list_remove(self%orders, self%tpool(id)%sl_order)
if (self%tpool(id)%tp_order > 0) call list_remove(self%orders, self%tpool(id)%tp_order)
self%tpool(id)%exit_price = price
self%tpool(id)%exit_bar = time_index
self%closed = [self%closed, id]
commission = self%commission(self%tpool(id)%size, price)
self%cash = self%cash + self%trade_pl(id) - commission
open_commission = self%commission(self%tpool(id)%size, self%tpool(id)%entry_price)
self%tpool(id)%commissions = commission + open_commission
end subroutine broker_close_trade

subroutine broker_open_trade(self, price, size, sl, tp, time_index, tag, has_tag)
class(broker_t), intent(inout) :: self
real(kind=dp), intent(in) :: price, size, sl, tp
integer, intent(in) :: time_index
character(len=*), intent(in) :: tag
logical, intent(in) :: has_tag
type(trade_t) :: t
integer :: id
t%size = size
t%entry_price = price
t%entry_bar = time_index
t%tag = tag
t%has_tag = has_tag
id = new_trade_id(self, t)
self%trades = [self%trades, id]
self%cash = self%cash - self%commission(size, price)
if (tp /= 0) call self%set_contingent(id, 'tp', tp)
if (sl /= 0) call self%set_contingent(id, 'sl', sl)
end subroutine broker_open_trade

! ---------------------------------------------------------------- strategy

!> set a parameter: override for a strategy with parameters (select case on name)
!> and call default_set_param for unknown names
subroutine default_set_param(self, name, value)
class(strategy_t), intent(inout) :: self
character(len=*), intent(in) :: name
real(kind=dp), intent(in) :: value
call bt_error("Strategy '"//self%class_name()//"' is missing parameter '"//trim(name)//"'.")
if (.false.) print *, value
end subroutine default_set_param

!> the name of the strategy's class (override it; Strategy by default)
function strategy_class_name(self) result(s)
class(strategy_t), intent(in) :: self
character(len=:), allocatable :: s
s = 'Strategy'
if (.false.) print *, self%n
end function strategy_class_name

!> the strategy's name with the parameters it was run with, e.g. SmaCross(fast=11)
function strategy_to_str(self) result(s)
class(strategy_t), intent(in) :: self
character(len=:), allocatable :: s, p
integer :: k
s = self%class_name()
p = ''
if (allocated(self%params)) then
   do k = 1, size(self%params)
      if (k > 1) p = p//','
      p = p//trim(self%params(k)%name)//'='//num_str(self%params(k)%value, self%params(k)%is_int)
   end do
end if
if (len(p) > 0) s = s//'('//p//')'
end function strategy_to_str

!> declare an indicator (Strategy.I) and return its number: name labels it in
!> the trades table; scatter indicators and those with warmup false (backtesting.py's
!> indicators not kept as attributes of the strategy) do not delay the start
integer function strategy_I_1d(self, values, name, overlay, scatter, warmup) result(k)
class(strategy_t), intent(inout) :: self
real(kind=dp), intent(in) :: values(:)
character(len=*), intent(in), optional :: name
logical, intent(in), optional :: overlay, scatter, warmup
k = strategy_I_2d(self, reshape(values, [1, size(values)]), name, overlay, scatter, warmup)
end function strategy_I_1d

integer function strategy_I_2d(self, values, name, overlay, scatter, warmup) result(k)
class(strategy_t), intent(inout) :: self
real(kind=dp), intent(in) :: values(:, :)       !< (rows, bars)
character(len=*), intent(in), optional :: name
logical, intent(in), optional :: overlay, scatter, warmup
type(indicator_t) :: ind
type(indicator_t), allocatable :: tmp(:)
character(len=16) :: buf
integer :: r, j, nin
real(kind=dp) :: x
if (size(values, 2) /= self%data%n()) call bt_error('Indicators must return arrays of the '// &
   'same length as `data`')
if (.not. allocated(self%indicators)) allocate (self%indicators(0))
k = size(self%indicators) + 1
ind%values = values
if (present(name)) then
   ind%name = name
else
   write (buf, '(i0)') k
   ind%name = 'I'//trim(buf)
end if
if (present(overlay)) then
   ind%overlay = overlay
else
   ! overlay if a strong majority of the values are within 30% of Close
   nin = 0
   do r = 1, size(values, 1)
      do j = 1, size(values, 2)
         x = values(r, j)/self%data%close(j)
         if (x < 1.4_dp .and. x > 0.6_dp) nin = nin + 1
      end do
   end do
   ind%overlay = real(nin, dp)/size(values) > 0.6_dp
end if
if (present(scatter)) ind%scatter = scatter
if (present(warmup)) ind%warmup = warmup
allocate (tmp(k))
tmp(1:k - 1) = self%indicators
tmp(k) = ind
call move_alloc(tmp, self%indicators)
end function strategy_I_2d

!> the value of indicator k (row 1 or row) ago bars before the current one
real(kind=dp) function strategy_ind(self, k, ago, row) result(v)
class(strategy_t), intent(in) :: self
integer, intent(in) :: k
integer, intent(in), optional :: ago, row
integer :: a, r
a = 0
if (present(ago)) a = ago
r = 1
if (present(row)) r = row
if (self%n - a < 1) then
   v = nan()
else
   v = self%indicators(k)%values(r, self%n - a)
end if
end function strategy_ind

!> lib.crossover of indicator k1 over indicator k2 at the current bar
logical function strategy_crossover(self, k1, k2) result(c)
class(strategy_t), intent(in) :: self
integer, intent(in) :: k1, k2
c = .false.
if (self%n < 2) return
c = self%ind(k1, 1) < self%ind(k2, 1) .and. self%ind(k1, 0) > self%ind(k2, 0)
end function strategy_crossover

subroutine place(self, sgn, size, limit, stop, sl, tp, tag, order)
class(strategy_t), intent(inout) :: self
real(kind=dp), intent(in) :: sgn
real(kind=dp), intent(in), optional :: size, limit, stop, sl, tp
character(len=*), intent(in), optional :: tag
integer, intent(out), optional :: order
real(kind=dp) :: s, l, st, a, b
integer :: id
s = full_equity
if (present(size)) s = size
if (.not. ((0 < s .and. s < 1) .or. (anint(s) == s .and. s >= 1))) call bt_error( &
   'size must be a positive fraction of equity, or a positive whole number of units')
l = opt0(limit); st = opt0(stop); a = opt0(sl); b = opt0(tp)
if (present(tag)) then
   id = self%broker%new_order(sgn*s, l, st, a, b, tag, .true., 0)
else
   id = self%broker%new_order(sgn*s, l, st, a, b, '', .false., 0)
end if
if (present(order)) order = id
contains
real(kind=dp) function opt0(x)
real(kind=dp), intent(in), optional :: x
opt0 = 0
if (present(x)) then
   if (.not. is_nan(x)) opt0 = x
end if
end function opt0
end subroutine place

!> place a long order: size a fraction of available liquidity (0 < size < 1) or a
!> whole number of units; limit, stop, sl (stop-loss) and tp (take-profit) prices
subroutine strategy_buy(self, size, limit, stop, sl, tp, tag, order)
class(strategy_t), intent(inout) :: self
real(kind=dp), intent(in), optional :: size, limit, stop, sl, tp
character(len=*), intent(in), optional :: tag
integer, intent(out), optional :: order
call place(self, 1.0_dp, size, limit, stop, sl, tp, tag, order)
end subroutine strategy_buy

!> place a short order (see buy)
subroutine strategy_sell(self, size, limit, stop, sl, tp, tag, order)
class(strategy_t), intent(inout) :: self
real(kind=dp), intent(in), optional :: size, limit, stop, sl, tp
character(len=*), intent(in), optional :: tag
integer, intent(out), optional :: order
call place(self, -1.0_dp, size, limit, stop, sl, tp, tag, order)
end subroutine strategy_sell

real(kind=dp) function strategy_equity(self)
class(strategy_t), intent(in) :: self
strategy_equity = self%broker%equity()
end function strategy_equity

real(kind=dp) function strategy_position_size(self)
class(strategy_t), intent(in) :: self
strategy_position_size = self%broker%position_size()
end function strategy_position_size

real(kind=dp) function strategy_position_pl(self)
class(strategy_t), intent(in) :: self
strategy_position_pl = self%broker%position_unrealized_pl()
end function strategy_position_pl

real(kind=dp) function strategy_position_pl_pct(self) result(r)
class(strategy_t), intent(in) :: self
real(kind=dp) :: total
total = self%broker%position_initial_value()
r = 0
if (total /= 0) r = self%broker%position_unrealized_pl()/total*100
end function strategy_position_pl_pct

logical function strategy_position_is_long(self)
class(strategy_t), intent(in) :: self
strategy_position_is_long = self%broker%position_size() > 0
end function strategy_position_is_long

logical function strategy_position_is_short(self)
class(strategy_t), intent(in) :: self
strategy_position_is_short = self%broker%position_size() < 0
end function strategy_position_is_short

!> close portion (1 by default) of each active trade
subroutine strategy_position_close(self, portion)
class(strategy_t), intent(inout) :: self
real(kind=dp), intent(in), optional :: portion
real(kind=dp) :: p
integer, allocatable :: t(:)
integer :: k
p = 1
if (present(portion)) p = portion
t = self%broker%trades
do k = 1, size(t)
   call self%broker%trade_close(t(k), p)
end do
end subroutine strategy_position_close

!> the ids of the orders waiting for execution
function strategy_orders(self) result(ids)
class(strategy_t), intent(in) :: self
integer, allocatable :: ids(:)
ids = self%broker%orders
end function strategy_orders

!> the ids of the active trades
function strategy_trades(self) result(ids)
class(strategy_t), intent(in) :: self
integer, allocatable :: ids(:)
ids = self%broker%trades
end function strategy_trades

function strategy_closed_trades(self) result(ids)
class(strategy_t), intent(in) :: self
integer, allocatable :: ids(:)
ids = self%broker%closed
end function strategy_closed_trades

type(order_t) function strategy_order(self, id) result(o)
class(strategy_t), intent(in) :: self
integer, intent(in) :: id
o = self%broker%opool(id)
end function strategy_order

type(trade_t) function strategy_trade(self, id) result(t)
class(strategy_t), intent(in) :: self
integer, intent(in) :: id
t = self%broker%tpool(id)
end function strategy_trade

!> cancel an order
subroutine strategy_cancel(self, id)
class(strategy_t), intent(inout) :: self
integer, intent(in) :: id
call self%broker%cancel_order(id)
end subroutine strategy_cancel

logical function strategy_is_contingent(self, id)
class(strategy_t), intent(in) :: self
integer, intent(in) :: id
strategy_is_contingent = self%broker%is_contingent(id)
end function strategy_is_contingent

!> close portion (1 by default) of a trade at the next market price
subroutine strategy_trade_close(self, id, portion)
class(strategy_t), intent(inout) :: self
integer, intent(in) :: id
real(kind=dp), intent(in), optional :: portion
real(kind=dp) :: p
p = 1
if (present(portion)) p = portion
call self%broker%trade_close(id, p)
end subroutine strategy_trade_close

!> set the stop-loss of a trade (Trade.sl = price); 0 or NaN cancels it
subroutine strategy_set_sl(self, id, price)
class(strategy_t), intent(inout) :: self
integer, intent(in) :: id
real(kind=dp), intent(in) :: price
call self%broker%set_contingent(id, 'sl', price)
end subroutine strategy_set_sl

subroutine strategy_set_tp(self, id, price)
class(strategy_t), intent(inout) :: self
integer, intent(in) :: id
real(kind=dp), intent(in) :: price
call self%broker%set_contingent(id, 'tp', price)
end subroutine strategy_set_tp

real(kind=dp) function strategy_trade_sl(self, id)
class(strategy_t), intent(in) :: self
integer, intent(in) :: id
strategy_trade_sl = self%broker%trade_sl(id)
end function strategy_trade_sl

real(kind=dp) function strategy_trade_tp(self, id)
class(strategy_t), intent(in) :: self
integer, intent(in) :: id
strategy_trade_tp = self%broker%trade_tp(id)
end function strategy_trade_tp

real(kind=dp) function strategy_trade_pl(self, id)
class(strategy_t), intent(in) :: self
integer, intent(in) :: id
strategy_trade_pl = self%broker%trade_pl(id)
end function strategy_trade_pl

real(kind=dp) function strategy_trade_pl_pct(self, id)
class(strategy_t), intent(in) :: self
integer, intent(in) :: id
strategy_trade_pl_pct = self%broker%trade_pl_pct(id)
end function strategy_trade_pl_pct

real(kind=dp) function strategy_trade_value(self, id)
class(strategy_t), intent(in) :: self
integer, intent(in) :: id
strategy_trade_value = self%broker%trade_value(id)
end function strategy_trade_value

!> data of the bar ago bars before the current one (self.data.Open[-1 - ago])
real(kind=dp) function strategy_open(self, ago)
class(strategy_t), intent(in) :: self
integer, intent(in), optional :: ago
strategy_open = self%data%open(self%n - opt_ago(ago))
end function strategy_open

real(kind=dp) function strategy_high(self, ago)
class(strategy_t), intent(in) :: self
integer, intent(in), optional :: ago
strategy_high = self%data%high(self%n - opt_ago(ago))
end function strategy_high

real(kind=dp) function strategy_low(self, ago)
class(strategy_t), intent(in) :: self
integer, intent(in), optional :: ago
strategy_low = self%data%low(self%n - opt_ago(ago))
end function strategy_low

real(kind=dp) function strategy_close(self, ago)
class(strategy_t), intent(in) :: self
integer, intent(in), optional :: ago
strategy_close = self%data%close(self%n - opt_ago(ago))
end function strategy_close

real(kind=dp) function strategy_volume(self, ago)
class(strategy_t), intent(in) :: self
integer, intent(in), optional :: ago
strategy_volume = self%data%volume(self%n - opt_ago(ago))
end function strategy_volume

!> the index value (seconds since 1970 for dates) of the current bar
integer(int64) function strategy_time(self, ago)
class(strategy_t), intent(in) :: self
integer, intent(in), optional :: ago
strategy_time = self%data%index(self%n - opt_ago(ago))
end function strategy_time

integer function opt_ago(ago)
integer, intent(in), optional :: ago
opt_ago = 0
if (present(ago)) opt_ago = ago
end function opt_ago

!> the bars the strategy's indicators need to warm up (_indicator_warmup_nbars):
!> the most leading NaN values of an indicator
integer function strategy_indicator_warmup(indicators) result(nbars)
type(indicator_t), intent(in), allocatable :: indicators(:)
integer :: k, r, j, first
nbars = 0
if (.not. allocated(indicators)) return
do k = 1, size(indicators)
   if (indicators(k)%scatter .or. .not. indicators(k)%warmup) cycle
   do r = 1, size(indicators(k)%values, 1)
      first = 0
      do j = 1, size(indicators(k)%values, 2)
         if (.not. is_nan(indicators(k)%values(r, j))) then
            first = j - 1
            exit
         end if
      end do
      nbars = max(nbars, first)
   end do
end do
end function strategy_indicator_warmup

! ---------------------------------------------------------------- backtest

!> a backtest of strategy on data (Backtest(data, strategy, ...)); commission is
!> relative, commission_fixed in cash per order, or a function commission_func
function new_backtest(data, strategy, cash, spread, commission, commission_fixed, &
   commission_func, margin, trade_on_close, hedging, exclusive_orders, finalize_trades, &
   fractional_unit) result(bt)
type(ohlc_data), intent(in) :: data
class(strategy_t), intent(in) :: strategy
real(kind=dp), intent(in), optional :: cash, spread, commission, commission_fixed, margin, &
   fractional_unit
procedure(commission_fn), optional :: commission_func
logical, intent(in), optional :: trade_on_close, hedging, exclusive_orders, finalize_trades
type(backtest_t) :: bt
integer :: i
logical :: sorted
if (present(cash)) bt%cash = cash
if (present(spread)) bt%spread = spread
if (present(commission)) bt%commission_relative = commission
if (present(commission_fixed)) bt%commission_fixed = commission_fixed
if (present(commission_func)) bt%commission_user => commission_func
if (present(margin)) bt%margin = margin
if (present(trade_on_close)) bt%trade_on_close = trade_on_close
if (present(hedging)) bt%hedging = hedging
if (present(exclusive_orders)) bt%exclusive_orders = exclusive_orders
if (present(finalize_trades)) bt%finalize_trades = finalize_trades
if (present(fractional_unit)) bt%fractional_unit = fractional_unit
if (.not. (bt%cash > 0)) call bt_error('cash should be > 0')
if (.not. (0 < bt%margin .and. bt%margin <= 1)) call bt_error('margin should be between 0 and 1')
if (bt%commission_fixed < 0) call bt_error('Need fixed cash commission in $ >= 0')
if (.not. (-0.1_dp <= bt%commission_relative .and. bt%commission_relative < 0.1_dp)) &
   call bt_error("commission should be between -10% (e.g. market-maker's rebates) and 10% (fees)")
bt%data = data
if (data%n() == 0) call bt_error('OHLC `data` is empty')
if (.not. allocated(bt%data%volume)) then
   allocate (bt%data%volume(data%n()))
   bt%data%volume = nan()
end if
if (any(is_nan(data%open)) .or. any(is_nan(data%high)) .or. any(is_nan(data%low)) .or. &
   any(is_nan(data%close))) call bt_error('Some OHLC values are missing (NaN). Please strip '// &
   'those lines or fill them in.')
if (any(data%close > bt%cash) .and. bt%fractional_unit <= 0) call bt_warn('Some prices are '// &
   'larger than initial cash value. Note that fractional trading is not supported by this '// &
   'class. If you want to trade Bitcoin, increase initial cash, or trade uBTC or satoshis '// &
   'instead (see e.g. FractionalBacktest).')
sorted = .true.
do i = 2, data%n()
   if (data%index(i) < data%index(i - 1)) sorted = .false.
end do
if (.not. sorted) call bt_error('Data index is not sorted in ascending order: sort it')
if (.not. data%is_datetime) call bt_warn('Data index is not datetime. Assuming simple periods, '// &
   'but a datetime index is advised.')
allocate (bt%strategy, source=strategy)
end function new_backtest

!> run the backtest with strategy parameters params; returns the statistics
function backtest_run(self, params) result(st)
class(backtest_t), intent(in) :: self
type(param_t), intent(in), optional :: params(:)
type(stats_t) :: st
class(strategy_t), allocatable :: s
type(ohlc_data), pointer :: d
type(trades_table) :: tt
integer :: k, start, n, nbars
logical :: oom, broke
allocate (d)
d = self%data
if (self%fractional_unit > 0) then
   d%open = d%open*self%fractional_unit
   d%high = d%high*self%fractional_unit
   d%low = d%low*self%fractional_unit
   d%close = d%close*self%fractional_unit
   d%volume = d%volume/self%fractional_unit
end if
n = d%n()
allocate (s, source=self%strategy)
s%data => d
s%n = n
if (allocated(s%indicators)) deallocate (s%indicators)
allocate (s%indicators(0))
! the broker
s%broker%data => d
s%broker%n = n
s%broker%cash = self%cash
s%broker%spread = self%spread
s%broker%leverage = 1/self%margin
s%broker%commission_fixed = self%commission_fixed
s%broker%commission_relative = self%commission_relative
s%broker%commission_user => self%commission_user
s%broker%trade_on_close = self%trade_on_close
s%broker%hedging = self%hedging
s%broker%exclusive_orders = self%exclusive_orders
allocate (s%broker%equity_log(n))
s%broker%equity_log = nan()
allocate (s%broker%opool(16), s%broker%tpool(16), s%broker%orders(0), s%broker%trades(0), &
   s%broker%closed(0))
! the parameters
allocate (s%params(0))
if (present(params)) then
   do k = 1, size(params)
      call s%set_param(trim(params(k)%name), params(k)%value)
   end do
   s%params = params
end if
call s%init()
nbars = strategy_indicator_warmup(s%indicators)
start = 1 + nbars
broke = .false.
do k = start, n - 1
   s%n = k + 1
   s%broker%n = k + 1
   call s%broker%next(oom)
   if (oom) then
      broke = .true.
      exit
   end if
   call s%next()
end do
if (.not. broke) then
   if (self%finalize_trades) then
      do k = size(s%broker%trades), 1, -1
         call s%broker%trade_close(s%broker%trades(k), 1.0_dp)
      end do
      if (start < n) call s%broker%next(oom)
   else if (size(s%broker%trades) > 0) then
      call bt_warn('Some trades remain open at the end of backtest. Use `finalize_trades=.true.` '// &
         'to close them and include them in stats.')
   end if
end if
s%n = n
s%broker%n = n
! equity: backfilled, then the cash
do k = n - 1, 1, -1
   if (is_nan(s%broker%equity_log(k))) s%broker%equity_log(k) = s%broker%equity_log(k + 1)
end do
where (is_nan(s%broker%equity_log)) s%broker%equity_log = s%broker%cash
tt = trades_from_broker(s)
st = compute_stats(tt, s%broker%equity_log, d, nbars, 0.0_dp, s%to_str(), s%indicators, &
   has_commissions=.true.)
if (self%fractional_unit > 0) call unscale_fractional(st, self%fractional_unit)
deallocate (s)
deallocate (d)
end function backtest_run

!> the trades table of the closed trades, with the indicators' values at entry
!> and exit
function trades_from_broker(s) result(tt)
class(strategy_t), intent(in) :: s
type(trades_table) :: tt
integer :: m, k, id
m = size(s%broker%closed)
call tt%allocate(m)
do k = 1, m
   id = s%broker%closed(k)
   associate (t => s%broker%tpool(id))
      tt%size(k) = t%size
      tt%entry_bar(k) = t%entry_bar
      tt%exit_bar(k) = t%exit_bar
      tt%entry_price(k) = t%entry_price
      tt%exit_price(k) = t%exit_price
      tt%sl(k) = s%broker%trade_sl(id)
      tt%tp(k) = s%broker%trade_tp(id)
      tt%pnl(k) = s%broker%trade_pl(id)
      tt%commission(k) = t%commissions
      tt%return_pct(k) = s%broker%trade_pl_pct(id)
      tt%entry_time(k) = s%data%index(t%entry_bar + 1)
      tt%exit_time(k) = s%data%index(t%exit_bar + 1)
      tt%tag(k) = t%tag
      tt%has_tag(k) = t%has_tag
   end associate
end do
call tt%add_indicators(s%indicators)
end function trades_from_broker

!> FractionalBacktest: trades in units and prices of the asset, overlay
!> indicators in its prices
subroutine unscale_fractional(st, unit)
type(stats_t), intent(inout) :: st
real(kind=dp), intent(in) :: unit
integer :: k
st%trades%size = st%trades%size*unit
st%trades%entry_price = st%trades%entry_price/unit
st%trades%exit_price = st%trades%exit_price/unit
st%trades%tp = st%trades%tp/unit
st%trades%sl = st%trades%sl/unit
if (allocated(st%indicators)) then
   do k = 1, size(st%indicators)
      if (st%indicators(k)%overlay) st%indicators(k)%values = st%indicators(k)%values/unit
   end do
end if
end subroutine unscale_fractional

end module bt_core
