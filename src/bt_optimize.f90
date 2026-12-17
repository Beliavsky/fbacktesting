!> Optimization of strategy parameters (backtesting.py's Backtest.optimize): an
!> exhaustive or randomized grid search, or model-based search with SAMBO
!> (fsambo's SCE-UA), maximizing a statistic.
module bt_optimize
use bt_util
use bt_stats
use bt_core
use sklearn_pcg64_rng, only: pcg64_random_state
use sambo, only: minimize, objective_t, constraint_t, optimize_result, space_t, make_space, &
   dimension_t, int_dim, real_dim, cat_dim
implicit none
private
public :: opt_param, opt_values, heatmap_t, optimize, maximize_fn, constraint_fn, &
   multi_optimize, optimize_result

!> the values of a parameter to search: integers (kind 'i'), floats ('f') or
!> categories ('c', values taken as they are, unordered for SAMBO)
type :: opt_param
   character(len=32) :: name = ''
   real(kind=dp), allocatable :: values(:)
   character :: kind = 'i'
end type opt_param

interface opt_values
   module procedure opt_values_int, opt_values_real
end interface opt_values

!> the value of the statistic maximized for each parameter combination tried
!> (the heatmap Series): params(combination, parameter)
type :: heatmap_t
   character(len=32), allocatable :: names(:)
   real(kind=dp), allocatable :: params(:, :)
   real(kind=dp), allocatable :: values(:)
   character(len=:), allocatable :: name
contains
   procedure :: write_csv => heatmap_write_csv
end type heatmap_t

abstract interface
   !> a statistic to maximize from the statistics of a run
   real(kind=dp) function maximize_fn(st)
      import :: stats_t, dp
      type(stats_t), intent(in) :: st
   end function maximize_fn
   !> whether a combination of parameter values (in the order given) is admissible
   logical function constraint_fn(values)
      import :: dp
      real(kind=dp), intent(in) :: values(:)
   end function constraint_fn
end interface

!> the objective for SAMBO: minus the statistic of a run, memoized
type, extends(objective_t) :: bt_objective
   type(backtest_t), pointer :: bt => null()
   type(opt_param), allocatable :: grid(:)
   character(len=:), allocatable :: key
   procedure(maximize_fn), pointer, nopass :: func => null()
   real(kind=dp), allocatable :: seen_x(:, :), seen_y(:)
contains
   procedure :: f => bt_objective_f
end type bt_objective

type, extends(constraint_t) :: bt_constraint
   type(opt_param), allocatable :: grid(:)
   procedure(constraint_fn), pointer, nopass :: func => null()
contains
   procedure :: ok => bt_constraint_ok
end type bt_constraint

contains

type(opt_param) function opt_values_int(name, values) result(p)
character(len=*), intent(in) :: name
integer, intent(in) :: values(:)
p%name = name
p%values = real(values, dp)
p%kind = 'i'
end function opt_values_int

!> the values of a parameter; kind 'c' makes them categories
type(opt_param) function opt_values_real(name, values, kind) result(p)
character(len=*), intent(in) :: name
real(kind=dp), intent(in) :: values(:)
character, intent(in), optional :: kind
p%name = name
p%values = values
p%kind = 'f'
if (present(kind)) p%kind = kind
end function opt_values_real

!> the parameters of a combination
function to_params(grid, x) result(p)
type(opt_param), intent(in) :: grid(:)
real(kind=dp), intent(in) :: x(:)
type(param_t) :: p(size(grid))
integer :: k
do k = 1, size(grid)
   p(k)%name = grid(k)%name
   p(k)%value = x(k)
   p(k)%is_int = grid(k)%kind == 'i' .or. (grid(k)%kind == 'c' .and. x(k) == aint(x(k)))
end do
end function to_params

real(kind=dp) function score(st, key, func)
type(stats_t), intent(in) :: st
character(len=*), intent(in) :: key
procedure(maximize_fn), optional :: func
if (present(func)) then
   score = func(st)
else
   score = st%get(key)
end if
end function score

!> the number of combinations: of the admissible ones if there are fewer than
!> 10000 in all and a constraint (backtesting.py's _grid_size)
integer function grid_size(grid, constraint) result(n)
type(opt_param), intent(in) :: grid(:)
procedure(constraint_fn), optional :: constraint
integer :: k, total
integer, allocatable :: pos(:)
n = 1
do k = 1, size(grid)
   n = n*size(grid(k)%values)
end do
if (n < 10000 .and. present(constraint)) then
   total = n
   n = 0
   allocate (pos(size(grid)))
   pos = 1
   do k = 1, total
      if (constraint(combo(grid, pos))) n = n + 1
      call advance(grid, pos)
   end do
end if
end function grid_size

function combo(grid, pos) result(x)
type(opt_param), intent(in) :: grid(:)
integer, intent(in) :: pos(:)
real(kind=dp) :: x(size(grid))
integer :: k
do k = 1, size(grid)
   x(k) = grid(k)%values(pos(k))
end do
end function combo

!> the next combination in itertools.product order (the last parameter fastest)
subroutine advance(grid, pos)
type(opt_param), intent(in) :: grid(:)
integer, intent(inout) :: pos(:)
integer :: k
do k = size(grid), 1, -1
   pos(k) = pos(k) + 1
   if (pos(k) <= size(grid(k)%values)) return
   pos(k) = 1
end do
end subroutine advance

!> optimize the strategy's parameters over grid, maximizing the statistic named
!> maximize ('SQN' by default) or the function maximize_func; method 'grid'
!> (default) or 'sambo'. max_tries limits the runs (a fraction of the grid if at
!> most 1); constraint admits combinations; random_state seeds the random choices.
!> Returns the statistics of the best run and optionally the heatmap of all runs
!> and SAMBO's result.
function optimize(bt, grid, maximize, maximize_func, method, max_tries, constraint, &
   random_state, heatmap, optimization) result(st)
type(backtest_t), intent(in), target :: bt
type(opt_param), intent(in) :: grid(:)
character(len=*), intent(in), optional :: maximize, method
procedure(maximize_fn), optional :: maximize_func
real(kind=dp), intent(in), optional :: max_tries
procedure(constraint_fn), optional :: constraint
integer, intent(in), optional :: random_state
type(heatmap_t), intent(out), optional :: heatmap
type(optimize_result), intent(out), optional :: optimization
type(stats_t) :: st
character(len=:), allocatable :: key, m
integer :: k
key = 'SQN'
if (present(maximize)) key = maximize
if (.not. present(maximize_func) .and. .not. is_stats_key(key)) call bt_error('`maximize`, if '// &
   'str, must match a key in the result of backtest.run()')
m = 'grid'
if (present(method)) m = method
if (size(grid) == 0) call bt_error('Need some strategy parameters to optimize')
do k = 1, size(grid)
   if (size(grid(k)%values) == 0) call bt_error("Optimization variable '"//trim(grid(k)%name)// &
      "' is passed no optimization values")
end do
if (present(optimization) .and. m /= 'sambo') call bt_error("return_optimization=True only "// &
   "valid if method='sambo'")
select case (m)
case ('grid')
   st = optimize_grid(bt, grid, key, maximize_func, max_tries, constraint, random_state, heatmap)
case ('sambo', 'skopt')
   st = optimize_sambo(bt, grid, key, maximize_func, max_tries, constraint, random_state, &
      heatmap, optimization)
case default
   call bt_error("Method should be 'grid' or 'sambo', not "//m)
end select
end function optimize

function optimize_grid(bt, grid, key, maximize_func, max_tries, constraint, random_state, &
   heatmap) result(st)
type(backtest_t), intent(in) :: bt
type(opt_param), intent(in) :: grid(:)
character(len=*), intent(in) :: key
procedure(maximize_fn), optional :: maximize_func
real(kind=dp), intent(in), optional :: max_tries
procedure(constraint_fn), optional :: constraint
integer, intent(in), optional :: random_state
type(heatmap_t), intent(out), optional :: heatmap
type(stats_t) :: st, s
type(pcg64_random_state) :: rng
real(kind=dp) :: frac, u
real(kind=dp), allocatable :: combos(:, :), values(:), x(:)
integer, allocatable :: pos(:)
integer :: total, k, j, nc, best, clock
logical :: admissible
frac = 1
if (present(max_tries)) then
   if (0 < max_tries .and. max_tries <= 1) then
      frac = max_tries
   else
      frac = max_tries/grid_size(grid, constraint)
   end if
end if
if (present(random_state)) then
   call rng%seed(int(random_state, int64))
else
   call system_clock(clock)
   call rng%seed(int(modulo(clock, 2147483647), int64))
end if
total = 1
do k = 1, size(grid)
   total = total*size(grid(k)%values)
end do
allocate (combos(size(grid), total), pos(size(grid)))
pos = 1
nc = 0
do k = 1, total
   x = combo(grid, pos)
   admissible = .true.
   if (present(constraint)) admissible = constraint(x)
   if (admissible) then
      ! numpy's Generator.random(): 53 random bits
      u = real(ishft(rng%raw_uint64(), -11), dp)*2.0_dp**(-53)
      if (u <= frac) then
         nc = nc + 1
         combos(:, nc) = x
      end if
   end if
   call advance(grid, pos)
end do
if (nc == 0) call bt_error('No admissible parameter combinations to test')
if (nc > 300) call bt_warn('Searching for best of many configurations.')
allocate (values(nc))
values = nan()
do j = 1, nc
   s = bt%run(to_params(grid, combos(:, j)))
   if (s%n_trades > 0) values(j) = score(s, key, maximize_func)
end do
if (all(is_nan(values))) then
   st = bt%run(to_params(grid, combos(:, 1)))
else
   best = 0
   do j = 1, nc
      if (is_nan(values(j))) cycle
      if (best == 0) then
         best = j
      else if (values(j) > values(best)) then
         best = j
      end if
   end do
   st = bt%run(to_params(grid, combos(:, best)))
end if
if (present(heatmap)) then
   heatmap%names = [(grid(k)%name, k=1, size(grid))]
   heatmap%params = transpose(combos(:, 1:nc))
   heatmap%values = values
   if (present(maximize_func)) then
      heatmap%name = ''
   else
      heatmap%name = key
   end if
end if
end function optimize_grid

real(kind=dp) function bt_objective_f(self, x) result(y)
class(bt_objective), intent(inout) :: self
real(kind=dp), intent(in) :: x(:)
real(kind=dp) :: v(size(x))
type(stats_t) :: s
integer :: k
v = values_of(self%grid, x)
do k = 1, size(self%seen_y)
   if (all(self%seen_x(:, k) == v)) then
      y = self%seen_y(k)
      if (is_nan(y)) y = 0
      return
   end if
end do
s = self%bt%run(to_params(self%grid, v))
if (associated(self%func)) then
   y = -self%func(s)
else
   y = -s%get(self%key)
end if
self%seen_x = reshape([self%seen_x, v], [size(v), size(self%seen_y) + 1])
self%seen_y = [self%seen_y, y]
if (is_nan(y)) y = 0
end function bt_objective_f

logical function bt_constraint_ok(self, x)
class(bt_constraint), intent(inout) :: self
real(kind=dp), intent(in) :: x(:)
bt_constraint_ok = self%func(values_of(self%grid, x))
end function bt_constraint_ok

!> the parameter values of a SAMBO point (categories by their index)
function values_of(grid, x) result(v)
type(opt_param), intent(in) :: grid(:)
real(kind=dp), intent(in) :: x(:)
real(kind=dp) :: v(size(x))
integer :: k
do k = 1, size(grid)
   if (grid(k)%kind == 'c') then
      v(k) = grid(k)%values(nint(x(k)) + 1)
   else
      v(k) = x(k)
   end if
end do
end function values_of

function optimize_sambo(bt, grid, key, maximize_func, max_tries, constraint, random_state, &
   heatmap, optimization) result(st)
type(backtest_t), intent(in), target :: bt
type(opt_param), intent(in) :: grid(:)
character(len=*), intent(in) :: key
procedure(maximize_fn), optional :: maximize_func
real(kind=dp), intent(in), optional :: max_tries
procedure(constraint_fn), optional :: constraint
integer, intent(in), optional :: random_state
type(heatmap_t), intent(out), optional :: heatmap
type(optimize_result), intent(out), optional :: optimization
type(stats_t) :: st
type(bt_objective), target :: obj
type(bt_constraint), target :: con
type(dimension_t) :: dims(size(grid))
type(space_t), target :: space
type(optimize_result) :: res
character(len=32), allocatable :: labels(:)
real(kind=dp), allocatable :: xv(:, :), fv(:)
integer :: tries, k, j, seed, nu
integer, allocatable :: order(:)
tries = 200
if (present(max_tries)) then
   if (0 < max_tries .and. max_tries <= 1) then
      tries = max(1, int(max_tries*grid_size(grid, constraint)))
   else
      tries = nint(max_tries)
   end if
end if
do k = 1, size(grid)
   select case (grid(k)%kind)
   case ('i')
      dims(k) = int_dim(nint(minval(grid(k)%values)), nint(maxval(grid(k)%values)) + 1)
   case ('f')
      dims(k) = real_dim(minval(grid(k)%values), maxval(grid(k)%values))
   case default
      allocate (labels(size(grid(k)%values)))
      do j = 1, size(labels)
         labels(j) = num_str(grid(k)%values(j), grid(k)%values(j) == aint(grid(k)%values(j)))
      end do
      dims(k) = cat_dim(labels)
      deallocate (labels)
   end select
end do
space = make_space(dims)
obj%bt => bt
obj%grid = grid
obj%key = key
if (present(maximize_func)) obj%func => maximize_func
allocate (obj%seen_x(size(grid), 0), obj%seen_y(0))
seed = 0
if (present(random_state)) seed = random_state
if (present(constraint)) then
   con%grid = grid
   con%func => constraint
   res = minimize(obj, space, method='sceua', seed=seed, constraints=con, max_iter=tries)
else
   res = minimize(obj, space, method='sceua', seed=seed, max_iter=tries)
end if
res%x = values_of(grid, res%x)
do j = 1, size(res%xv, 1)
   res%xv(j, :) = values_of(grid, res%xv(j, :))
end do
st = bt%run(to_params(grid, res%x))
if (present(heatmap)) then
   ! unique points (the last value of each), sorted
   allocate (xv(0, size(grid)), fv(0))
   do j = 1, size(res%xv, 1)
      nu = 0
      do k = 1, size(fv)
         if (all(xv(k, :) == res%xv(j, :))) nu = k
      end do
      if (nu > 0) then
         fv(nu) = -res%funv(j)
      else
         xv = reshape([transpose(xv), res%xv(j, :)], [size(fv) + 1, size(grid)], order=[2, 1])
         fv = [fv, -res%funv(j)]
      end if
   end do
   order = sort_rows(xv)
   heatmap%names = [(grid(k)%name, k=1, size(grid))]
   heatmap%params = xv(order, :)
   heatmap%values = fv(order)
   if (present(maximize_func)) then
      heatmap%name = ''
   else
      heatmap%name = key
   end if
end if
if (present(optimization)) optimization = res
end function optimize_sambo

!> the order of the rows of x sorted lexicographically
function sort_rows(x) result(order)
real(kind=dp), intent(in) :: x(:, :)
integer, allocatable :: order(:)
integer :: i, j, t
order = [(i, i=1, size(x, 1))]
do i = 2, size(order)
   t = order(i)
   j = i - 1
   do while (j >= 1)
      if (.not. less(x(t, :), x(order(j), :))) exit
      order(j + 1) = order(j)
      j = j - 1
   end do
   order(j + 1) = t
end do
contains
logical function less(a, b)
real(kind=dp), intent(in) :: a(:), b(:)
integer :: k
less = .false.
do k = 1, size(a)
   if (a(k) < b(k)) then
      less = .true.
      return
   else if (a(k) > b(k)) then
      return
   end if
end do
end function less
end function sort_rows

subroutine heatmap_write_csv(self, path)
class(heatmap_t), intent(in) :: self
character(len=*), intent(in) :: path
integer :: u, j, k
open (newunit=u, file=path, status='replace', action='write')
do k = 1, size(self%names)
   write (u, '(a)', advance='no') trim(self%names(k))//','
end do
write (u, '(a)') self%name
do j = 1, size(self%values)
   do k = 1, size(self%names)
      write (u, '(a)', advance='no') num_str(self%params(j, k), self%params(j, k) == &
         aint(self%params(j, k)))//','
   end do
   if (is_nan(self%values(j))) then
      write (u, '(a)') ''
   else
      write (u, '(a)') py_repr(self%values(j))
   end if
end do
close (u)
end subroutine heatmap_write_csv

!> optimize the backtest bt on each data set (MultiBacktest.optimize): the
!> heatmap of each
function multi_optimize(bt, datas, grid, maximize, maximize_func, method, max_tries, &
   constraint, random_state) result(heatmaps)
type(backtest_t), intent(in) :: bt
type(ohlc_data), intent(in) :: datas(:)
type(opt_param), intent(in) :: grid(:)
character(len=*), intent(in), optional :: maximize, method
procedure(maximize_fn), optional :: maximize_func
real(kind=dp), intent(in), optional :: max_tries
procedure(constraint_fn), optional :: constraint
integer, intent(in), optional :: random_state
type(heatmap_t), allocatable :: heatmaps(:)
type(backtest_t), target :: b
type(stats_t) :: st
integer :: k
allocate (heatmaps(size(datas)))
do k = 1, size(datas)
   b = new_backtest(datas(k), bt%strategy, cash=bt%cash, spread=bt%spread, &
      commission=bt%commission_relative, commission_fixed=bt%commission_fixed, margin=bt%margin, &
      trade_on_close=bt%trade_on_close, hedging=bt%hedging, exclusive_orders=bt%exclusive_orders, &
      finalize_trades=bt%finalize_trades, fractional_unit=bt%fractional_unit)
   if (associated(bt%commission_user)) b%commission_user => bt%commission_user
   st = optimize(b, grid, maximize, maximize_func, method, max_tries, constraint, random_state, &
      heatmaps(k))
end do
end function multi_optimize

end module bt_optimize
