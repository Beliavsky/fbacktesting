!> Example strategies (backtesting.py's test strategies): SmaCross, the crossover
!> of a fast and a slow simple moving average of the closing price.
module bt_examples
use bt_util
use bt_core
implicit none
private
public :: sma_cross

!> buy when the fast moving average crosses over the slow one, sell when it
!> crosses under (parameters fast and slow, 10 and 30 by default)
type, extends(strategy_t) :: sma_cross
   integer :: fast = 10, slow = 30
   integer :: sma1 = 0, sma2 = 0          !< indicator numbers
contains
   procedure :: init => sma_cross_init
   procedure :: next => sma_cross_next
   procedure :: set_param => sma_cross_set_param
   procedure :: class_name => sma_cross_class_name
end type sma_cross

contains

subroutine sma_cross_init(self)
class(sma_cross), intent(inout) :: self
self%sma1 = self%I(sma(self%data%close, self%fast), name='SMA(C,'//num_str(real(self%fast, dp), &
   .true.)//')')
self%sma2 = self%I(sma(self%data%close, self%slow), name='SMA(C,'//num_str(real(self%slow, dp), &
   .true.)//')')
end subroutine sma_cross_init

subroutine sma_cross_next(self)
class(sma_cross), intent(inout) :: self
if (self%crossover(self%sma1, self%sma2)) then
   call self%position_close()
   call self%buy()
else if (self%crossover(self%sma2, self%sma1)) then
   call self%position_close()
   call self%sell()
end if
end subroutine sma_cross_next

subroutine sma_cross_set_param(self, name, value)
class(sma_cross), intent(inout) :: self
character(len=*), intent(in) :: name
real(kind=dp), intent(in) :: value
select case (name)
case ('fast'); self%fast = nint(value)
case ('slow'); self%slow = nint(value)
case default
   call default_set_param(self, name, value)
end select
end subroutine sma_cross_set_param

function sma_cross_class_name(self) result(s)
class(sma_cross), intent(in) :: self
character(len=:), allocatable :: s
s = 'SmaCross'
if (.false.) print *, self%n
end function sma_cross_class_name

end module bt_examples
