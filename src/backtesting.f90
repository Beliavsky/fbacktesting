!> fbacktesting: a translation of backtesting.py (https://github.com/kernc/backtesting.py,
!> AGPL-3.0) to Fortran, without plotting. `use backtesting` gives access to everything.
module backtesting
use bt_util
use bt_stats
use bt_core
use bt_lib
use bt_optimize
use bt_examples
implicit none
public
end module backtesting
