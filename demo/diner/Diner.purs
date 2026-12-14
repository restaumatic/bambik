module Diner
  ( Bill
  , Clock
  , Cooked
  , Course
  , Diner
  , DinerRow
  , Dish
  , DishSales
  , Group
  , Line
  , Offer
  , OnLine
  , Order
  , Portions
  , Price
  , Receipt
  , Sales
  , Seating
  , Stage
  , Standing
  , Station
  , TableLine
  , Taken
  , Ticket
  , TicketRow
  , Time
  , Turned
  , addedLine
  , addUnit
  , billLine
  , billsPage
  , billsState
  , billTotalLine
  , browseState
  , clockPeriod
  , isFirstPage
  , isFirstSalesPage
  , isLastPage
  , isLastSalesPage
  , isAdded
  , isLineSoldOut
  , isOffMenu
  , isPlated
  , isSinglePortion
  , isSoldOut
  , isZeroed
  , itemLine
  , kitchenState
  , lineTotalLine
  , markReady
  , menuPage
  , nextPage
  , nextSalesPage
  , numberLine
  , offerLine
  , offerState
  , openService
  , orderDish
  , orderItemsLine
  , orderTotalLine
  , paceFace
  , pageLine
  , paidPage
  , paidState
  , paidTotalLine
  , paymentLine
  , placeOrder
  , plateDish
  , portionAdded
  , portionRemoved
  , portionsZeroed
  , previousPage
  , previousSalesPage
  , quantityLine
  , readyLine
  , receiptLine
  , removalLine
  , removeDish
  , returnUnit
  , salesAmountLine
  , salesPage
  , salesPageLine
  , searchState
  , seatings
  , servedLine
  , serveTable
  , settle
  , soldAmountLine
  , soldQuantityLine
  , soughtSales
  , soughtState
  , standings
  , stockPage
  , swatchFace
  , tableAvailability
  , tableFace
  , tableLines
  , tableName
  , tableState
  , takingsLine
  , ticketLine
  , ticketsPage
  , ticketState
  , waitLine
  , zeroingLine
  ) where

import Prelude (Ordering, bind, clamp, compare, const, map, max, min, mod, not, pure, show, top, ($), (&&), (*), (+), (-), (/), (/=), (<), (<$>), (<*>), (<=), (<>), (==), (>), (>=), (||))

import Data.Array (all, any, filter, find, foldl, length, mapMaybe, null, range, slice, snoc, sortBy, sortWith)
import Data.Foldable (sum)
import Data.Map (Map)
import Data.Int (fromString)
import Data.Map as Map
import Data.Record.Known (known)
import Data.Set as Set
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (Pattern(..), Replacement(..), contains, joinWith, replaceAll, split, toLower, trim)
import Data.String as Data.String
import Data.String.CodeUnits (toCharArray)
import Data.Tuple (Tuple(..))
import Data.Variant (default, match, on)
import Data.Variant.Case (caseText)
import Diner.Service as Service
import Effect.Aff (Aff)
import Type.Proxy (Proxy(..))

-- | The restaurant during a service: the station being worked at, the
-- | group of dishes and the dish being looked for in the stockroom and, each
-- | on their own, on the menu and in the statistics, the table being served, the rows to a page and
-- | the pages turned to, and the day itself — the dishes on offer with their
-- | stock, the hall's tables, every order, and the time the service was opened at.
type Diner = { | DinerRow () }

type DinerRow r =
  ( "Grupa magazynu" :: Group
  , "Grupa menu" :: Group
  , "Grupa statystyk" :: Group
  , "Stanowisko" :: Station
  , "Szukaj w magazynie" :: String
  , "Szukaj w menu" :: String
  , "Szukaj w statystykach" :: String
  , dishes :: Array Dish
  , opened :: Time
  , orders :: Array Order
  , perPage :: { list :: Int, tiles :: Int }
  , table :: Int
  , tables :: Int
  , turned :: Array Turned
  | r
  )

-- | Where in the restaurant one works: the stockroom, the hall, the kitchen,
-- | the pass, or the day's books (takings, then sales per dish).
type Station =
  [ "Magazyn" :: {}
  , "Sala" :: {}
  , "Kuchnia" :: {}
  , "Wydawka" :: {}
  , "Raport" :: {}
  , "Statystyki" :: {}
  ]

-- | The dishes browsed while nothing is searched for: every course, or one
-- | of them.
type Group =
  [ "Wszystkie" :: {}
  , "Przystawki" :: {}
  , "Zupy" :: {}
  , "Makarony" :: {}
  , "Dania główne" :: {}
  , "Desery" :: {}
  ]

-- | A page turned to at a station: it is the one on screen there for as
-- | long as the group and the search it was turned at stand; a station
-- | shows its first page otherwise.
type Turned = { group :: Group, page :: Int, query :: String, station :: Station }

-- | A dish on the menu: its price, the course it belongs to and the
-- | portions left in stock.
type Dish = Service.Dish

-- | A price in złoty as written on the menu, a comma before the grosze.
type Price = Service.Price

-- | The courses of the menu, in the order they are served.
type Course = Service.Course

-- | Stock as counted, or as written when it cannot be read as a whole number.
type Portions = Service.Portions

-- | A table's order: numbered as orders are opened, its lines, and how far
-- | along it is.
type Order = Service.Order

-- | A dish ordered in some quantity, at the price in grosze it had when it
-- | was put on the order, and whether the kitchen has plated it.
type Line = Service.Line

-- | An order's life: taken at the table, cooking from the time it was placed,
-- | ready at the pass until it is paid, then paid for its total.
type Stage = Service.Stage

-- | A moment of local time, in seconds.
type Time = Service.Time

-- | A table of the hall: what it is up to, and whether it is the one being
-- | served.
type Seating =
  { number :: Int
  , served :: [ elsewhere :: {}, here :: {} ]
  , state :: Standing
  }

-- | What a table is up to: free, or as far as its open order has come.
type Standing =
  [ "wolny" :: {}
  , "zamawia" :: {}
  , "w kuchni" :: {}
  , "do zapłaty" :: {}
  ]

-- | A dish as the menu offers it to the table being served: the dish, and
-- | the portions of it already on the table's order.
type Offer = { added :: Int, "Cena" :: Price, group :: Course, name :: String, "Porcje" :: Portions }

-- | A line of the order being taken, at the price it was put on the order
-- | at, with the portions still in stock.
type TableLine = { dish :: String, left :: Int, price :: Int, quantity :: Int }

-- | What a button on a line of the order being taken asks with.
type OnLine = { | DinerRow ( line :: TableLine ) }

-- | What asking about the order being taken ends in: the order changed, or
-- | placed with the kitchen.
type Taken = [ "Zamówienie zmienione" :: Diner, "Zamówienie złożone" :: Diner ]

-- | An order in the kitchen.
type Ticket = { | TicketRow () }

type OnTicket = { | DinerRow ( ticket :: Ticket ) }

-- | What asking about a ticket ends in: a dish plated, or the order at the
-- | pass.
type Cooked = [ "Danie na talerzu" :: Diner, "Zamówienie na wydawce" :: Diner ]

type TicketRow r = ( lines :: Array Line, number :: Int, placed :: Time, table :: Int | r )

-- | What a ready order owes.
type Bill = { number :: Int, placed :: Time, table :: Int, total :: Int }

type OnBill = { | DinerRow ( bill :: Bill ) }

-- | The wall clock's time of day, as the lines that read the time are fed it.
type Clock = { hours :: Int, minutes :: Int, seconds :: Int }

-- | A paid order.
type Receipt =
  { lines :: Array Line
  , number :: Int
  , placed :: Time
  , table :: Int
  , total :: Int
  }

-- | What the paid orders sold of one dish, and for how much.
type DishSales = { amount :: Int, dish :: String, quantity :: Int }

-- | The statistics station's row: the day beside the sales of the dishes
-- | looked for, derived once per feed for every line of the station.
type Sales = { | DinerRow ( sought :: Array DishSales ) }

-- | The service opened on the day as the back office has it: the first free
-- | table being served, every dish looked through, the first page
-- | everywhere.
openService :: {} -> Aff [ "Serwis otwarty" :: Diner ]
openService _ = do
  day <- Service.today
  pure
    ( ."Serwis otwarty"
        { "Grupa magazynu": ."Wszystkie" {}
        , "Grupa menu": ."Wszystkie" {}
        , "Grupa statystyk": ."Wszystkie" {}
        , "Stanowisko": ."Sala" {}
        , "Szukaj w magazynie": ""
        , "Szukaj w menu": ""
        , "Szukaj w statystykach": ""
        , dishes: day.dishes
        , opened: day.now
        , orders: day.orders
        , perPage: { list: 10, tiles: 24 }
        , table: fromMaybe 1 (find (\table -> not (any (\o -> o.table == table && not (isPaid o)) day.orders)) (range 1 day.tables))
        , tables: day.tables
        , turned: []
        }
    )

-- | How often the clock is read.
clockPeriod :: { ms :: Number }
clockPeriod = { ms: 1000.0 }

-- | Where the rows on screen stand among all of them, `21–30 z 312`.
pageLine :: Diner -> String
pageLine diner = pageLineOf (listed diner) diner

-- | Nothing before the rows on screen.
isFirstPage :: Diner -> Boolean
isFirstPage diner = isFirstPageOf (listed diner) diner

-- | Nothing after the rows on screen.
isLastPage :: Diner -> Boolean
isLastPage diner = isLastPageOf (listed diner) diner

-- | The page before the one on screen.
previousPage :: Diner -> Aff [ "Strona odwrócona" :: Diner ]
previousPage diner = pure $ ."Strona odwrócona" $ previousPageOf (listed diner) diner

-- | The page after the one on screen.
nextPage :: Diner -> Aff [ "Strona odwrócona" :: Diner ]
nextPage diner = pure $ ."Strona odwrócona" $ nextPageOf (listed diner) diner

-- | The statistics' page words, over the sales looked for as the station
-- | derives them once per feed (`derived`): the same page as every other
-- | station's, counted on the derived field instead of read again.
salesPageLine :: Sales -> String
salesPageLine sales = pageLineOf (length sales.sought) sales

isFirstSalesPage :: Sales -> Boolean
isFirstSalesPage sales = isFirstPageOf (length sales.sought) sales

isLastSalesPage :: Sales -> Boolean
isLastSalesPage sales = isLastPageOf (length sales.sought) sales

previousSalesPage :: Sales -> Aff [ "Strona odwrócona" :: Sales ]
previousSalesPage sales = pure $ ."Strona odwrócona" $ previousPageOf (length sales.sought) sales

nextSalesPage :: Sales -> Aff [ "Strona odwrócona" :: Sales ]
nextSalesPage sales = pure $ ."Strona odwrócona" $ nextPageOf (length sales.sought) sales

pageLineOf :: forall r. Int -> { | DinerRow r } -> String
pageLineOf count diner =
  if count == 0 then "0 z 0"
  else show (first + 1) <> "–" <> show (min count (first + rowsPerPage diner)) <> " z " <> show count
  where
  first = pageOf count diner * rowsPerPage diner

isFirstPageOf :: forall r. Int -> { | DinerRow r } -> Boolean
isFirstPageOf count diner = pageOf count diner == 0

isLastPageOf :: forall r. Int -> { | DinerRow r } -> Boolean
isLastPageOf count diner = pageOf count diner == lastPage count diner

previousPageOf :: forall r. Int -> { | DinerRow r } -> { | DinerRow r }
previousPageOf count diner = turnedTo (pageOf count diner - 1) diner

nextPageOf :: forall r. Int -> { | DinerRow r } -> { | DinerRow r }
nextPageOf count diner = turnedTo (pageOf count diner + 1) diner

-- | How dishes are being found: browsed by group, or searched for by name
-- | across every group.
browseState :: Diner -> [ browsing :: {}, searching :: {} ]
browseState diner = if wanted diner == "" then .browsing {} else .searching {}

-- | The group browsed and the name searched for at the station being worked
-- | at: the stockroom's, the hall's, the statistics', and none at the
-- | stations that list no dishes.
finding :: forall r. { | DinerRow r } -> { group :: Group, query :: String }
finding diner = match
  { "Magazyn": \_ -> { group: diner."Grupa magazynu", query: diner."Szukaj w magazynie" }
  , "Sala": \_ -> { group: diner."Grupa menu", query: diner."Szukaj w menu" }
  , "Kuchnia": \_ -> nothing
  , "Wydawka": \_ -> nothing
  , "Raport": \_ -> nothing
  , "Statystyki": \_ -> { group: diner."Grupa statystyk", query: diner."Szukaj w statystykach" }
  } diner."Stanowisko"
  where
  nothing = { group: ."Wszystkie" {}, query: "" }

-- | Whether the station being worked at has any dish to list.
searchState :: Diner -> [ found :: {}, none :: {} ]
searchState diner = if listed diner == 0 then .none {} else .found {}

-- | The dishes on the stockroom's page, by name.
stockPage :: Diner -> Array Dish
stockPage diner = paged diner (sortWith _.name (sought diner))

-- | No portion left to order; stock that cannot be read counts as none.
isSoldOut :: Dish -> Boolean
isSoldOut dish = portionsOf dish == 0

-- | Stock counted at exactly zero.
isZeroed :: Dish -> Boolean
isZeroed dish = dish."Porcje" == .count 0

-- | Nothing of the dish can be ordered: none in stock, or no price that
-- | can be read.
isOffMenu :: Offer -> Boolean
isOffMenu { "Cena": written, "Porcje": portions } = not (isOrderable { "Cena": written, "Porcje": portions })

-- | A dish's price and the portions of it left to order.
offerLine :: Offer -> String
offerLine { "Cena": written, "Porcje": portions } = maybe "bez ceny" money (priceRead written) <> " · " <> availability
  where
  availability =
    if isOrderable { "Cena": written, "Porcje": portions } then "dostępne: " <> show (portionsOf { "Porcje": portions })
    else "niedostępne"

-- | Whether any of the dish is on the table's order yet.
offerState :: Offer -> [ added :: {}, untouched :: {} ]
offerState offer = if isAdded offer then .added {} else .untouched {}

-- | Some of the dish is on the table's order.
isAdded :: Offer -> Boolean
isAdded { added } = added > 0

-- | The portions of a dish on the table's order, as a multiple beside its
-- | name.
addedLine :: Offer -> String
addedLine { added } = "×" <> show added

-- | The question asked before a dish's stock is zeroed.
zeroingLine :: Dish -> String
zeroingLine { name } = "Wyzerować porcje dania " <> name <> "?"

-- | One portion more in stock.
portionAdded :: Dish -> Aff [ "Porcje zmienione" :: Dish ]
portionAdded dish = pure $ ."Porcje zmienione" $ withPortions (_ + 1) dish

-- | One portion fewer in stock, never below zero.
portionRemoved :: Dish -> Aff [ "Porcje zmienione" :: Dish ]
portionRemoved dish = pure $ ."Porcje zmienione" $ withPortions (_ - 1) dish

-- | Stock set to zero, whatever it read before.
portionsZeroed :: Dish -> Aff [ "Porcje zmienione" :: Dish ]
portionsZeroed dish = pure $ ."Porcje zmienione" $ dish { "Porcje" = .count 0 }

-- | Every table of the hall, in order: free, or as far as its open order
-- | has come.
seatings :: Diner -> Array Seating
seatings diner = map seating (range 1 diner.tables)
  where
  open = Map.fromFoldable (mapMaybe (\o -> map (Tuple o.table) (openState o)) diner.orders)
  seating number =
    { number
    , served: if number == diner.table then .here {} else .elsewhere {}
    , state: fromMaybe (."wolny" {}) (Map.lookup number open)
    }
  openState { stage } = match
    { taking: \_ -> Just (."zamawia" {})
    , cooking: \_ -> Just (."w kuchni" {})
    , ready: \_ -> Just (."do zapłaty" {})
    , paid: \_ -> Nothing
    } stage

-- | Everything a table can be up to, each under its name.
standings :: Array { name :: String, state :: Standing }
standings = map (\state -> { name: caseText state, state }) [ ."wolny" {}, ."zamawia" {}, ."w kuchni" {}, ."do zapłaty" {} ]

-- | A table's number.
numberLine :: Seating -> String
numberLine { number } = show number

-- | A table by its name and what it is up to.
tableName :: Seating -> String
tableName { number, state } = "Stolik " <> show number <> " · " <> caseText state

-- | A table's colour, by what it is up to, framed when it is the one being
-- | served.
tableFace :: Seating -> String
tableFace { served, state } =
  "display: flex; flex-direction: column; align-items: center; justify-content: center; height: 44px; border-radius: 8px; "
    <> frame
    <> colourOf state
  where
  frame = match
    { here: \_ -> "outline: 3px solid var(--md-sys-color-primary, #6750a4); outline-offset: -3px; font-weight: 700; "
    , elsewhere: \_ -> ""
    } served

-- | The colour of a thing a table can be up to, as a patch beside its name.
swatchFace :: { name :: String, state :: Standing } -> String
swatchFace { state } =
  "display: inline-flex; align-items: center; justify-content: center; width: 24px; height: 24px; border-radius: 6px; "
    <> colourOf state

-- | Grey while free, blue while taking an order, orange while the kitchen
-- | cooks, green once the order waits to be paid.
colourOf :: Standing -> String
colourOf = match
  { "wolny": \_ -> "background: #e7e0ec;"
  , "zamawia": \_ -> "background: #cfe4ff;"
  , "w kuchni": \_ -> "background: #ffdcc2;"
  , "do zapłaty": \_ -> "background: #cdeccd;"
  }

-- | The picked table is the one being served.
serveTable :: { | DinerRow ( seating :: Seating ) } -> Aff [ "Stolik obsługiwany" :: Diner ]
serveTable picked = pure $ ."Stolik obsługiwany" $ (known picked) { table = picked.seating.number }

-- | The table being served and what it is up to: free, taking an order, or
-- | which order it waits for, where that order is and since when.
servedLine :: { | DinerRow ( time :: Clock ) } -> String
servedLine diner = "Stolik " <> show diner.table <> " · " <> maybe "wolny" standing (find (\o -> o.table == diner.table && not (isPaid o)) diner.orders)
  where
  standing { number, stage } = match
    { taking: \_ -> "zamawia"
    , cooking: \{ placed } -> placedLine number "w kuchni" placed
    , ready: \{ placed } -> placedLine number "do zapłaty" placed
    , paid: \_ -> "wolny"
    } stage
  placedLine number place placed =
    "zamówienie #" <> show number <> " " <> place <> ", złożone " <> show (minutesWaited placed diner.time) <> " min temu"

-- | Whether the table being served can take an order.
tableAvailability :: Diner -> [ busy :: {}, free :: {} ]
tableAvailability diner = if isBusy diner then .busy {} else .free {}

-- | The table being served: busy with an order in progress, idle with nothing
-- | ordered yet, or taking an order.
tableState :: Diner -> [ busy :: {}, idle :: {}, taking :: {} ]
tableState diner
  | isBusy diner = .busy {}
  | null (tableLines diner) = .idle {}
  | true = .taking {}

-- | The order being taken at the table being served, priced.
tableLines :: Diner -> Array TableLine
tableLines diner = maybe [] (\order -> mapMaybe priced order.lines) (takenAt diner)
  where
  priced { dish, price, quantity } = map (\d -> { dish, quantity, price, left: if isOrderable d then portionsOf d else 0 }) (find (\d -> d.name == dish) diner.dishes)

-- | A line of one portion: one fewer would remove it.
isSinglePortion :: TableLine -> Boolean
isSinglePortion { quantity } = quantity == 1

-- | No portion left in stock to add to the line.
isLineSoldOut :: TableLine -> Boolean
isLineSoldOut { left } = left == 0

-- | A line's amount: the price it was ordered at times its quantity.
lineTotalLine :: TableLine -> String
lineTotalLine { price, quantity } = money (price * quantity)

-- | What the order being taken comes to, at the prices its lines were
-- | ordered at.
orderTotalLine :: Diner -> String
orderTotalLine diner = money (sum (map (\l -> l.price * l.quantity) (tableLines diner)))

-- | The question asked before a line is removed.
removalLine :: OnLine -> String
removalLine { line: { dish, quantity } } = "Usunąć " <> show quantity <> " × " <> dish <> " z zamówienia?"

-- | The dishes on the menu's page, by name, each with the portions of it on
-- | the order being taken.
menuPage :: Diner -> Array Offer
menuPage diner = map offer (paged diner (sortWith _.name (sought diner)))
  where
  taken = Map.fromFoldable (map (\l -> Tuple l.dish l.quantity) (maybe [] _.lines (takenAt diner)))
  offer { "Cena": written, group, name, "Porcje": portions } =
    { added: fromMaybe 0 (Map.lookup name taken), "Cena": written, group, name, "Porcje": portions }

-- | One portion of the named dish onto the table's order, taken from stock.
orderDish :: { | DinerRow ( offer :: Offer ) } -> Aff [ "Danie zamówione" :: Diner ]
orderDish picked = pure $ ."Danie zamówione" $ withOneMore picked.offer.name (known picked)

-- | One more portion of a line's dish, taken from stock.
addUnit :: OnLine -> Aff Taken
addUnit picked = pure $ ."Zamówienie zmienione" $ withOneMore picked.line.dish (known picked)

-- | One portion fewer, back in stock; the last portion of a line removes the
-- | line, and the last line the order.
returnUnit :: OnLine -> Aff Taken
returnUnit picked = pure $ ."Zamówienie zmienione" $ case takenAt diner of
  Just order -> diner
    { dishes = map (\d -> if d.name == name then withPortions (_ + 1) d else d) diner.dishes
    , orders = mapMaybe (\o -> if o.number == order.number then fewer o else Just o) diner.orders
    }
  Nothing -> diner
  where
  diner = known picked
  name = picked.line.dish
  fewer o = case mapMaybe oneFewer o.lines of
    [] -> Nothing
    lines -> Just o { lines = lines }
  oneFewer l
    | l.dish /= name = Just l
    | l.quantity < 2 = Nothing
    | true = Just l { quantity = l.quantity - 1 }

-- | A line off the order, all its portions back in stock; the last line
-- | removes the order.
removeDish :: OnLine -> Aff Taken
removeDish picked = pure $ ."Zamówienie zmienione" $ case takenAt diner of
  Just order -> diner
    { dishes = map (\d -> if d.name == name then withPortions (_ + ordered order) d else d) diner.dishes
    , orders = mapMaybe (\o -> if o.number == order.number then without o else Just o) diner.orders
    }
  Nothing -> diner
  where
  diner = known picked
  name = picked.line.dish
  ordered order = maybe 0 _.quantity (find (\l -> l.dish == name) order.lines)
  without o = case filter (\l -> l.dish /= name) o.lines of
    [] -> Nothing
    lines -> Just o { lines = lines }

-- | Places the order being taken with the kitchen: once the service has
-- | taken it, it is cooking, placed at the time it was sent.
placeOrder :: { | DinerRow ( time :: Clock ) } -> Aff Taken
placeOrder sent = do
  number <- Service.taken (maybe 0 _.number (takenAt diner))
  pure (."Zamówienie złożone" (advanced number cooked diner))
  where
  diner = known sent
  cooked = on (Proxy @"taking") (\_ -> Just (.cooking { placed: momentAt sent.time diner })) (default Nothing)

-- | Whether the kitchen has anything to cook.
kitchenState :: Diner -> [ busy :: {}, cleared :: {} ]
kitchenState diner = if any isCooking diner.orders then .busy {} else .cleared {}

-- | The tickets on the kitchen's page, oldest sent first.
ticketsPage :: Diner -> Array Ticket
ticketsPage diner = paged diner (cooking diner)

-- | An order is plated once every line is.
ticketState :: Ticket -> [ plated :: {}, plating :: {} ]
ticketState { lines } = if all isPlated lines then .plated {} else .plating {}

-- | A line the kitchen has plated.
isPlated :: Line -> Boolean
isPlated { state } = state == .plated {}

-- | An order's number, table and the time it was placed.
ticketLine :: Ticket -> String
ticketLine { number, placed, table } = "#" <> show number <> " · Stolik " <> show table <> " · " <> clockText placed

-- | The minutes an order has waited.
waitLine :: forall r. { placed :: Time, time :: Clock | r } -> String
waitLine { placed, time } = show (minutesWaited placed time) <> " min"

-- | How a wait reads: plain while the order is fresh, marked once it is
-- | late, alarming once it is overdue.
paceFace :: forall r. { placed :: Time, time :: Clock | r } -> String
paceFace { placed, time } = pace (minutesWaited placed time)
  where
  pace waited
    | waited < lateAfter = ""
    | waited < overdueAfter = "color: var(--md-sys-color-tertiary, #7d5260); font-weight: 700;"
    | true = "color: var(--md-sys-color-error, #b3261e); font-weight: 700;"

-- | A line as quantity × dish.
itemLine :: Line -> String
itemLine { dish, quantity } = show quantity <> " × " <> dish

-- | A dish of an order plated.
plateDish :: { | DinerRow ( ticket :: { | TicketRow ( line :: Line ) } ) } -> Aff Cooked
plateDish picked = pure $ ."Danie na talerzu" $ diner
  { orders = map (\o -> if o.number == number then o { lines = map plated o.lines } else o) diner.orders }
  where
  diner = known picked
  { number, line: { dish } } = picked.ticket
  plated l = if l.dish == dish then l { state = .plated {} } else l

-- | The question asked before an order is passed on as ready.
readyLine :: OnTicket -> String
readyLine { ticket: { number, table } } = "Przekazać zamówienie #" <> show number <> " dla stolika " <> show table <> " na wydawkę?"

-- | A cooking order goes to the pass; an order at any other stage stays as
-- | it is.
markReady :: OnTicket -> Aff Cooked
markReady picked = pure $ ."Zamówienie na wydawce" $ advanced picked.ticket.number ready (known picked)
  where
  ready = on (Proxy @"cooking") (\{ placed } -> Just (.ready { placed })) (default Nothing)

-- | Whether any order at the pass is waiting to be paid.
billsState :: Diner -> [ pending :: {}, settled :: {} ]
billsState diner = if any isReady diner.orders then .pending {} else .settled {}

-- | The bills on the pass's page, the longest waiting first: what each
-- | order there owes, at the prices its dishes were ordered at.
billsPage :: Diner -> Array Bill
billsPage diner = mapMaybe bill (paged diner (sortBy oldestFirst (filter isReady diner.orders)))
  where
  bill { number, table, lines, stage } = on (Proxy @"ready")
    ( \{ placed } -> Just
        { number
        , table
        , placed
        , total: sum (map (\l -> l.quantity * l.price) lines)
        }
    )
    (default Nothing)
    stage

-- | A billed order's number and table.
billLine :: Bill -> String
billLine { number, table } = "#" <> show number <> " · stolik " <> show table

-- | A bill's total.
billTotalLine :: Bill -> String
billTotalLine { total } = money total

-- | The question asked before a bill is taken as paid.
paymentLine :: OnBill -> String
paymentLine { bill: { number, table, total } } =
  "Przyjąć " <> money total <> " za zamówienie #" <> show number <> " ze stolika " <> show table <> "?"

-- | An order at the pass paid for its bill's total; an order at any other
-- | stage stays as it is.
settle :: OnBill -> Aff [ "Rachunek zapłacony" :: Diner ]
settle picked = pure $ ."Rachunek zapłacony" $ advanced number paid (known picked)
  where
  { number, total } = picked.bill
  paid = on (Proxy @"ready") (\{ placed } -> Just (.paid { placed, total })) (default Nothing)

-- | Whether anything has been sold yet.
paidState :: Diner -> [ none :: {}, some :: {} ]
paidState diner = if null (receipts diner) then .none {} else .some {}

-- | The receipts on the report's page, the latest placed first.
paidPage :: Diner -> Array Receipt
paidPage diner = paged diner (sortBy (\a b -> compare b.placed a.placed <> compare b.number a.number) (receipts diner))

-- | A paid order's number, table and the time it was placed: an order of
-- | the last 24 hours placed at a later time of day than it is now was
-- | placed yesterday.
receiptLine :: { lines :: Array Line, number :: Int, placed :: Time, table :: Int, time :: Clock, total :: Int } -> String
receiptLine { number, placed, table, time } =
  "#" <> show number <> " · stolik " <> show table <> " · " <> (if mod placed 86400 > secondOfDay time then "wczoraj " else "") <> clockText placed

-- | An order's lines, in the order they were taken.
orderItemsLine :: Receipt -> String
orderItemsLine { lines } = joinWith ", " (map itemLine lines)

-- | What a paid order was paid.
paidTotalLine :: Receipt -> String
paidTotalLine { total } = money total

-- | The day's takings: every paid order's total.
takingsLine :: Diner -> String
takingsLine diner = money (sum (map _.total (receipts diner)))

-- | The dishes on the statistics' page, the best selling first.
salesPage :: Sales -> Array DishSales
salesPage sales = paged sales sales.sought

-- | What one dish sold for.
salesAmountLine :: DishSales -> String
salesAmountLine { amount } = money amount

-- | What the dishes looked for sold for together.
soldAmountLine :: Sales -> String
soldAmountLine sales = money (sum (map _.amount sales.sought))

-- | How many portions of the dishes looked for were sold.
soldQuantityLine :: Sales -> String
soldQuantityLine sales = show (sum (map _.quantity sales.sought))

-- | Whether any dish looked for has sold.
soughtState :: Sales -> [ found :: {}, none :: {} ]
soughtState sales = if null sales.sought then .none {} else .found {}

-- | A number of portions.
quantityLine :: forall r. { quantity :: Int | r } -> String
quantityLine { quantity } = show quantity

-- | Minutes of waiting after which an order is late, and after which it is
-- | overdue.
lateAfter :: Int
lateAfter = 15

overdueAfter :: Int
overdueAfter = 30

-- | The dishes looked for: while a name is searched for, the dishes of every
-- | group whose name contains it, whatever the letter case; otherwise the
-- | dishes of the group being browsed.
sought :: forall r. { | DinerRow r } -> Array Dish
sought diner@{ dishes } =
  if wanted diner == "" then filter grouped dishes
  else filter (\d -> contains (Pattern (wanted diner)) (toLower d.name)) dishes
  where
  { group } = finding diner
  grouped d = group == ."Wszystkie" {} || caseText group == caseText d.group

-- | The name searched for, as it is compared: trimmed, in lower case.
wanted :: forall r. { | DinerRow r } -> String
wanted diner = toLower (trim (finding diner).query)

-- | How many rows the station being worked at lists.
listed :: Diner -> Int
listed diner = match
  { "Magazyn": \_ -> length (sought diner)
  , "Sala": \_ -> length (sought diner)
  , "Kuchnia": \_ -> length (cooking diner)
  , "Wydawka": \_ -> length (filter isReady diner.orders)
  , "Raport": \_ -> length (receipts diner)
  , "Statystyki": \_ -> length (soughtSales diner)
  } diner."Stanowisko"

-- | Rows to a page at the station being worked at, at least one: the hall's
-- | menu is tiles, every other station a list.
rowsPerPage :: forall r. { | DinerRow r } -> Int
rowsPerPage diner = max 1 (if diner."Stanowisko" == ."Sala" {} then diner.perPage.tiles else diner.perPage.list)

-- | The last page of `count` rows, counting from zero.
lastPage :: forall r. Int -> { | DinerRow r } -> Int
lastPage count diner = max 0 ((count - 1) / rowsPerPage diner)

-- | The page on screen of `count` rows, counting from zero: the one turned
-- | to at this station while the group and the search were what they are
-- | now, never beyond the last, and the first when none was.
pageOf :: forall r. Int -> { | DinerRow r } -> Int
pageOf count diner = maybe 0 (\{ page } -> clamp 0 (lastPage count diner) page)
  (find (\t -> t.station == diner."Stanowisko" && t.query == query && t.group == group) diner.turned)
  where
  { group, query } = finding diner

-- | The rows of the page on screen.
paged :: forall a r. { | DinerRow r } -> Array a -> Array a
paged diner rows = slice first (first + rowsPerPage diner) rows
  where
  first = pageOf (length rows) diner * rowsPerPage diner

-- | A page turned to at the station being worked at, under the group and
-- | the search as they stand, in place of the one turned to there before.
turnedTo :: forall r. Int -> { | DinerRow r } -> { | DinerRow r }
turnedTo page diner = diner
  { turned = snoc (filter (\t -> t.station /= diner."Stanowisko") diner.turned)
      { group: (finding diner).group, page: max 0 page, query: (finding diner).query, station: diner."Stanowisko" }
  }

-- | The kitchen's queue: cooking orders, the longest waiting first, with the
-- | minutes each has waited.
cooking :: Diner -> Array Ticket
cooking diner = mapMaybe ticket (sortBy oldestFirst (filter isCooking diner.orders))
  where
  ticket { lines, number, stage, table } = on (Proxy @"cooking")
    (\{ placed } -> Just { lines, number, placed, table })
    (default Nothing)
    stage

-- | The paid orders, as placed.
receipts :: Diner -> Array Receipt
receipts diner = mapMaybe receipt diner.orders
  where
  receipt { lines, number, stage, table } = on (Proxy @"paid")
    ( \{ placed, total } -> Just
        { lines
        , number
        , placed
        , table
        , total
        }
    )
    (default Nothing)
    stage

-- | The sales of the dishes looked for, the best selling first.
soughtSales :: Diner -> Array DishSales
soughtSales diner = filter (\{ dish } -> Set.member dish names) (dishSales diner)
  where
  names = Set.fromFoldable (map _.name (sought diner))

-- | Sales per dish over the paid orders, at the prices the dishes were
-- | ordered at: the dish that sold for the most first, dishes level on
-- | that by name; a dish nobody bought is left out.
dishSales :: Diner -> Array DishSales
dishSales diner = sortBy (\a b -> compare b.amount a.amount <> compare a.dish b.dish) (map sales (Map.toUnfoldable sold))
  where
  sold :: Map String { amount :: Int, quantity :: Int }
  sold = Map.fromFoldableWith (\a b -> { amount: a.amount + b.amount, quantity: a.quantity + b.quantity }) do
    { lines } <- receipts diner
    { dish, price, quantity } <- lines
    pure (Tuple dish { amount: price * quantity, quantity })
  sales (Tuple dish { amount, quantity }) = { amount, dish, quantity }

-- | Orders by the time they were placed, then by number; an order not yet
-- | placed after every placed one.
oldestFirst :: Order -> Order -> Ordering
oldestFirst a b = compare (placedAt a) (placedAt b) <> compare a.number b.number
  where
  placedAt { stage } = match
    { taking: \_ -> top
    , cooking: \{ placed } -> placed
    , ready: \{ placed } -> placed
    , paid: \{ placed } -> placed
    } stage

-- | A price as written, in grosze: whole złoty, then at most a comma and one
-- | or two digits of grosze, spaces between the thousands allowed; anything
-- | else cannot be read.
priceRead :: Price -> Maybe Int
priceRead written = case split (Pattern ",") (replaceAll (Pattern " ") (Replacement "") (replaceAll (Pattern "\x00a0") (Replacement "") (trim written))) of
  [ whole ] -> map (_ * 100) (digits 7 whole)
  [ whole, grosze ] -> case Data.String.length grosze of
    1 -> (\z g -> z * 100 + g * 10) <$> digits 7 whole <*> digits 1 grosze
    2 -> (\z g -> z * 100 + g) <$> digits 7 whole <*> digits 2 grosze
    _ -> Nothing
  _ -> Nothing
  where
  digits most text =
    if text /= "" && Data.String.length text <= most && all (\c -> c >= '0' && c <= '9') (toCharArray text) then fromString text
    else Nothing

-- | A dish that can be ordered: some of it is in stock and its price can be
-- | read.
isOrderable :: forall r. { "Cena" :: Price, "Porcje" :: Portions | r } -> Boolean
isOrderable dish = portionsOf dish > 0 && isJust (priceRead dish."Cena")

-- | Whole minutes from a moment of the last 24 hours until the clock's time.
minutesWaited :: Time -> Clock -> Int
minutesWaited placed time = mod (secondOfDay time - mod placed 86400 + 86400) 86400 / 60

-- | The first moment the clock reads `time` since the service was opened.
momentAt :: Clock -> Diner -> Time
momentAt time { opened } = if moment < opened then moment + 86400 else moment
  where
  moment = opened - mod opened 86400 + secondOfDay time

secondOfDay :: Clock -> Int
secondOfDay { hours, minutes, seconds } = hours * 3600 + minutes * 60 + seconds

-- | Portions to be had: stock that cannot be read, or is negative, counts
-- | as none.
portionsOf :: forall r. { "Porcje" :: Portions | r } -> Int
portionsOf dish = match { count: max 0, invalid: \_ -> 0 } dish."Porcje"

-- | Stock changed by `f`, never below zero; stock that cannot be read, or is
-- | negative, is left as it is, since what is really there is unknown.
withPortions :: (Int -> Int) -> Dish -> Dish
withPortions f dish = match
  { count: \n -> if n < 0 then dish else dish { "Porcje" = .count (max 0 (f n)) }
  , invalid: \_ -> dish
  } dish."Porcje"

-- | Whether the table being served has an order in the kitchen or at the
-- | pass: it takes no new order until that one is paid.
isBusy :: Diner -> Boolean
isBusy { orders, table } = any (\o -> o.table == table && (isCooking o || isReady o)) orders

-- | The order being taken at the table being served, if one is open.
takenAt :: Diner -> Maybe Order
takenAt { orders, table } = find (\o -> o.table == table && isTaking o) orders

-- | One portion of the named dish onto the table's order, taken from stock,
-- | opening a new order if none is being taken; a dish new to the order goes
-- | on it at the price it has now, a dish already on it keeps the price it
-- | was put on at. A busy table or a dish that cannot be ordered changes
-- | nothing.
withOneMore :: String -> Diner -> Diner
withOneMore name diner = case find (\d -> d.name == name && isOrderable d) diner.dishes of
  Just dish | not (isBusy diner) -> diner
    { dishes = map (\d -> if d.name == name then withPortions (_ - 1) d else d) diner.dishes
    , orders = case takenAt diner of
      Just order -> map (\o -> if o.number == order.number then o { lines = oneMore dish o.lines } else o) diner.orders
      Nothing -> snoc diner.orders
        { number: foldl max 0 (map _.number diner.orders) + 1
        , table: diner.table
        , stage: .taking {}
        , lines: oneMore dish []
        }
    }
  _ -> diner
  where
  oneMore dish lines =
    if any (\l -> l.dish == name) lines then map (\l -> if l.dish == name then l { quantity = l.quantity + 1 } else l) lines
    else snoc lines { dish: name, price: fromMaybe 0 (priceRead dish."Cena"), quantity: 1, state: .ordered {} }

-- | An order still being taken.
isTaking :: Order -> Boolean
isTaking { stage } = on (Proxy @"taking") (const true) (default false) stage

-- | An order in the kitchen.
isCooking :: Order -> Boolean
isCooking { stage } = on (Proxy @"cooking") (const true) (default false) stage

-- | An order at the pass, waiting to be paid.
isReady :: Order -> Boolean
isReady { stage } = on (Proxy @"ready") (const true) (default false) stage

-- | An order paid for.
isPaid :: Order -> Boolean
isPaid { stage } = on (Proxy @"paid") (const true) (default false) stage

-- | The numbered order moved on by `step`, from the stage it has in the
-- | model; a stage `step` does not allow stays as it is.
advanced :: Int -> (Stage -> Maybe Stage) -> Diner -> Diner
advanced number step diner = diner { orders = map advance diner.orders }
  where
  advance o = if o.number == number then maybe o (\stage -> o { stage = stage }) (step o.stage) else o

-- | A time as hours:minutes of its day.
clockText :: Time -> String
clockText time = show (mod (time / 3600) 24) <> ":" <> pad (mod (time / 60) 60)

-- | An amount in grosze as złoty, the thousands set apart: `18 311,50 zł`.
money :: Int -> String
money cents = thousands (cents / 100) <> "," <> pad (mod cents 100) <> "\x00a0zł"
  where
  thousands n = if n < 1000 then show n else thousands (n / 1000) <> "\x00a0" <> pad (mod n 1000 / 10) <> show (mod n 10)

-- | Two digits.
pad :: Int -> String
pad r = if r < 10 then "0" <> show r else show r
