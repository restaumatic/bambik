module OrderDashboardMDC3 (orderDashboardMDC3) where

import Prelude (Unit, ($), (#))

import DashboardControlsMDC3 (board, gauge, leaderboard, rangePicker, statTile, trendChart)
import Effect (Effect)
import OrderDashboardLogic (kitchenLoad, openingDay, orderFlow, ordersArrive, ordersCount, revenue, tickPeriod, topDishes)
import PUI (every, mvu, derived, required)
import PUI.Web (choice)
import PUI.Web.HTML (shown, body)
import PUI.Web.MDC3 (elevation5, topAppBar)
import QualifiedDo.Category as Category

orderDashboardMDC3 :: Effect Unit
orderDashboardMDC3 =
  body $
    elevation5 $
      topAppBar { title: "Order Dashboard" } $ ( Category.do
          every tickPeriod ordersArrive
          rangePicker @"Showing" {}
            [ choice @"Last minute", choice @"Last 15 min", choice @"Since open" ] # required
          board $ Category.do
            statTile { label: "Orders", unit: "placed" } # shown # derived { stat: ordersCount }
            statTile { label: "Revenue", unit: "EUR" } # shown # derived { stat: revenue }
            gauge { label: "Kitchen load" } # shown # derived { fraction: kitchenLoad }
            trendChart { label: "Order flow" } # shown # derived { trend: orderFlow }
            leaderboard { label: "Top dishes" } # shown # derived { entries: topDishes }
      ) # mvu openingDay
