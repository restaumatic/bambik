module FloorPlan (Carried, Done, Hall, HallRow, Spot, Standing, Table, TableRow, carriedTop, clearTable, dropTable, eveningHall, hallTables, isBlocked, isPicked, isSeated, landingSpot, occupancyBar, occupancyLine, pickedLine, pickedState, seatGuests, tableTop) where

import Prelude (map, not, pure, show, ($), (&&), (*), (+), (-), (/), (/=), (<), (<=), (<>), (==), (>=), (||))

import Data.Array (any, filter, find)
import Data.Foldable (sum)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), maybe)
import Data.Number (max, min, round, sqrt)
import Data.Variant (match)
import Effect.Aff (Aff)
import Record.Extra (pick)

-- | A point of the hall, in the plan's units: the hall is 600 wide and
-- | its floor 360 deep.
type Spot = { x :: Number, y :: Number }

-- | A table: its number, where its centre stands, how many it seats and
-- | whether a party sits at it.
type Table = { | TableRow () }

type TableRow r =
  ( at :: Spot
  , number :: String
  , party :: [ free :: {}, seated :: {} ]
  , seats :: Int
  | r
  )

-- | The hall: its tables, and the one the host last took hold of, which
-- | is the one guests are seated at and cleared from.
type Hall = { | HallRow () }

type HallRow r =
  ( picked :: [ none :: {}, table :: { number :: String } ]
  , tables :: Array Table
  | r
  )

-- | A table as the plan draws it: the table, and whether it is the one
-- | picked.
type Standing = { | TableRow ( standing :: [ other :: {}, picked :: {} ] ) }

-- | A table being carried: the hall as it stands, the table taken hold
-- | of with the point it was grabbed at, and how far it has been carried
-- | from there.
type Carried =
  { | HallRow
      ( by :: Spot
      , table :: { | TableRow ( from :: Spot, standing :: [ other :: {}, picked :: {} ] ) }
      )
  }

-- | What a turn of the hall comes to: the furniture moved, or a table
-- | changing hands.
type Done =
  [ "Hall rearranged" :: Hall
  , "Table turned" :: Hall
  ]

-- | The hall as the evening opens: six tables, two parties already in.
eveningHall :: Hall
eveningHall =
  { tables:
      [ { number: "1", at: { x: 80.0, y: 80.0 }, seats: 2, party: .free {} }
      , { number: "2", at: { x: 200.0, y: 80.0 }, seats: 2, party: .seated {} }
      , { number: "3", at: { x: 340.0, y: 100.0 }, seats: 4, party: .free {} }
      , { number: "4", at: { x: 500.0, y: 100.0 }, seats: 6, party: .seated {} }
      , { number: "5", at: { x: 140.0, y: 260.0 }, seats: 4, party: .free {} }
      , { number: "6", at: { x: 420.0, y: 260.0 }, seats: 8, party: .free {} }
      ]
  , picked: .none {}
  }

hallWidth :: Number
hallWidth = 600.0

floorDepth :: Number
floorDepth = 360.0

-- | Tables stand on a grid, so rows of them line up.
gridStep :: Number
gridStep = 20.0

-- | The room a waiter needs between two tables.
aisle :: Number
aisle = 8.0

-- | A table top grows with the seats around it.
topRadius :: Int -> Number
topRadius seats = 14.0 + 3.0 * toNumber seats

-- | The tables of the hall, each knowing whether it is the picked one.
hallTables :: Hall -> Array Standing
hallTables { tables, picked } = map standing tables
  where
  standing { number, at, seats, party } = { number, at, seats, party, standing: standingOf number }
  standingOf number = match
    { table: \t -> if t.number == number then .picked {} else .other {}
    , none: \_ -> .other {}
    } picked

-- | A table's top, drawn around the spot the table stands at.
tableTop :: Standing -> { x :: Number, y :: Number, r :: Number }
tableTop { seats } = { x: 0.0, y: 0.0, r: topRadius seats }

isSeated :: Standing -> Boolean
isSeated { party } = match { seated: \_ -> true, free: \_ -> false } party

isPicked :: Standing -> Boolean
isPicked { standing } = match { picked: \_ -> true, other: \_ -> false } standing

-- | Where a carried table would stand if let go now: where it stood,
-- | moved as far as it was carried, on the grid and wholly on the floor.
landingSpot :: Carried -> Spot
landingSpot { table: { at, seats }, by } =
  { x: within (onGrid (at.x + by.x)) hallWidth, y: within (onGrid (at.y + by.y)) floorDepth }
  where
  onGrid n = gridStep * round (n / gridStep)
  within n limit = max (topRadius seats) (min (limit - topRadius seats) n)

-- | The top of the table being carried, drawn around its landing spot.
carriedTop :: Carried -> { x :: Number, y :: Number, r :: Number }
carriedTop { table: { seats } } = { x: 0.0, y: 0.0, r: topRadius seats }

-- | A carried table cannot be put down outside the hall, nor closer to
-- | another table than an aisle.
isBlocked :: Carried -> Boolean
isBlocked carried@{ table, by, tables } = not onTheFloor || any crowds others
  where
  spot = landingSpot carried
  letGo = { x: table.from.x + by.x, y: table.from.y + by.y }
  onTheFloor = letGo.x >= 0.0 && letGo.x <= hallWidth && letGo.y >= 0.0 && letGo.y <= floorDepth
  others = filter (\t -> t.number /= table.number) tables
  crowds other = distance other.at spot < topRadius other.seats + topRadius table.seats + aisle

distance :: Spot -> Spot -> Number
distance a b = sqrt ((a.x - b.x) * (a.x - b.x) + (a.y - b.y) * (a.y - b.y))

-- | A table let go: it is the picked one from now on, and it stands at
-- | its landing spot unless that is blocked, in which case it stays
-- | where it was.
dropTable :: Carried -> Aff Done
dropTable carried@{ table, tables } = pure $ ."Hall rearranged" $ hall
  { picked = .table { number: table.number }
  , tables = if isBlocked carried then tables else map moved tables
  }
  where
  hall = pick carried :: Hall
  moved t = if t.number == table.number then t { at = landingSpot carried } else t

-- | A party sits down at the picked table.
seatGuests :: Hall -> Aff Done
seatGuests hall = pure $ ."Table turned" $ turned (.seated {}) hall

-- | The picked table's party has left.
clearTable :: Hall -> Aff Done
clearTable hall = pure $ ."Table turned" $ turned (.free {}) hall

turned :: [ free :: {}, seated :: {} ] -> Hall -> Hall
turned party hall@{ tables, picked } = hall { tables = map turn tables }
  where
  turn t = match
    { table: \p -> if p.number == t.number then t { party = party } else t
    , none: \_ -> t
    } picked

pickedTable :: Hall -> Maybe Table
pickedTable { tables, picked } = match
  { table: \p -> find (\t -> t.number == p.number) tables
  , none: \_ -> Nothing
  } picked

-- | Whether a table is picked, and if so whether it can take a party or
-- | has one.
pickedState :: Hall -> [ none :: {}, taken :: {}, vacant :: {} ]
pickedState hall = maybe (.none {}) (\t -> match { free: \_ -> .vacant {}, seated: \_ -> .taken {} } t.party) (pickedTable hall)

pickedLine :: Hall -> String
pickedLine hall = case pickedTable hall of
  Just t -> "Table " <> t.number <> " seats " <> show t.seats <> match { free: \_ -> " and is free.", seated: \_ -> " and has a party." } t.party
  Nothing -> "Drag a table to move it; press one to pick it."

seatsOf :: Array Table -> Int
seatsOf tables = sum (map _.seats tables)

seatsTaken :: Hall -> Int
seatsTaken { tables } = seatsOf (filter (\t -> match { seated: \_ -> true, free: \_ -> false } t.party) tables)

occupancyLine :: Hall -> String
occupancyLine hall = show (seatsTaken hall) <> " of " <> show (seatsOf hall.tables) <> " seats taken"

-- | The share of the hall's seats that are taken, as the filled part of
-- | a bar one wide and one tall.
occupancyBar :: Hall -> { x :: Number, y :: Number, width :: Number, height :: Number }
occupancyBar hall = { x: 0.0, y: 0.0, width: share (seatsOf hall.tables), height: 1.0 }
  where
  share all = if all == 0 then 0.0 else toNumber (seatsTaken hall) / toNumber all
