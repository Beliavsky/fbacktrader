!> fbacktrader: a translation of backtrader (https://github.com/mementum/backtrader,
!> Copyright (C) 2015-2023 Daniel Rodriguez, GPL-3.0) to Fortran, without plotting
!> and live trading. `use backtrader` gives access to everything.
module backtrader
use bt_base
use bt_feed
use bt_lines
use bt_broker
use bt_strategy
use bt_analyzers
use bt_resample
use bt_signal
use bt_filters
use bt_tearsheet
use bt_cerebro
implicit none
public
end module backtrader
