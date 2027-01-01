# Writing a bambik application

The rules for the two app modules the scaffold ships: the view module
(`src/<Suffix>.purs`, module `<App>.<Suffix>`, named by its design
system) and the business module beside it (`src/<App>.purs`, module
`<App>`: the app itself). [Code style](#code-style) is the strict
contract and [Formatting](#formatting) its layout; [Lines](#lines) is
the reference from the line you need to the word and the demo that
shows it; [Writing order](#writing-order) is how the two modules get
written. Other files of this skill point here and state no rules.

This file documents no component: what a word does, its signature and
its options are in the library's module headers
([Looking things up](#looking-things-up)). Words appear here only as
examples, each from a demo under `.spago/bambik/<tag>/demo/7guis/`,
`demo/nguis/` or `demo/diner/`. A demo's view module is named by its
design system (`MDC2.purs`, …, `HTML.purs`; modules `Counter.MDC2`, …,
`Counter.HTML`) and its twins share one business module, the app
itself (`Counter.purs`, module `Counter`), all in one directory, so read
whichever twin matches your design system.

## Terms

The library defines its words in its module headers, under
`.spago/bambik/<tag>/` (or rendered by `npx spago docs --open`); they
are not restated here:

- record, variant, label, component, shape, diagonal and mixed,
  strength, merge, operand, shared and disjoint, unit, residual operand,
  passes / refines / replaces, script, step, `≈` and `⊑`:
  `Data.Profunctor.Row`'s header
  (`extras/row-profunctor/Data/Profunctor/Row.purs`);
- the four arrows (narration, interaction, transaction, conclusion),
  state, seed, pane, leaf, leaf protocol, arming, gate: `PUI`'s header
  (`src/PUI.purs`);
- element, a label as the copy it draws, editor, display, status,
  design system, catalogue, vocabulary, twin: `PUI.Web`'s header
  (`src/PUI/Web.purs`);
- every other word of the library: its own doc comment.

What an application adds:

- **known**, **told**, **asked**, **done** — the four rows an app's
  cycle passes through, in this order, and then the first again:

  | Row | What it is |
  | --- | --- |
  | `{ known }` | what the app holds: the state, the row the seed's signature states |
  | `{ told }` | what a line of the view is fed: what is known, with what the view adds beside it — a derivation, the time, the item or the point a case was emitted from — and the state itself where nothing is added. On a screen, what is told is shown |
  | `[ asked ]` | a case named by its interaction, carrying what that interaction was told |
  | `[ done ]` | an outcome: a case named by a transaction, carrying what is known next |

  The four names are positions, not types: one row type may stand at
  several of them. The plain words name the same rows: the state
  (`PUI`'s word) is `{ known }`; **the row a line is fed** is `{ told }`;
  **an emitted case** is `[ asked ]`; **an outcome** is `[ done ]`. Each
  shape is the arrow between two of them:

  | Shape | Arrow | Example |
  | --- | --- | --- |
  | `}{` | narration, known → told: what is known is told, and edits are carried back | `filledTextField @"Email"`, `headline4 $ text countLine` |
  | `}[` | interaction, told → asked: the user acts on what is told, and the act leaves under its name | `button @"Count"` |
  | `][` | transaction, asked → done: what was asked is answered with what was done, at once or after a wait | `indeterminateLinearProgress # action @"Count" increment`, `indeterminateCircularProgress # action @"Charge card" chargeFlaky`, `confirmed @"Delete message" $ …` |
  | `]{` | conclusion, done → known: what was done becomes what is known, its case told by a status or not | `snackbar @"Card charged"`, `capture @"Counted"` |

  What becomes known is decided in the transactions alone: a
  transaction answers with what is known next under the case that says
  what was done, and a conclusion passes it on untouched. Every arrow
  carries business of its own: narration decides what is told (read
  functions, derivations, case functions), interaction which cases can be
  emitted and their names, a conclusion how a case is told. An
  interaction and a conclusion take no function but copy.
- **read function** — a pure function in the business module from
  what a line is told to what it shows (`countLine`).
- **transaction function** — the business function an `action` takes:
  from what was asked to what was done, under its case, in `Aff`
  (`increment`).
- **case function** — a pure function in the business module from what
  a line is told to a variant saying which case holds; what `provided`
  and `inCase` take (`bookingState`).
- **business module** — the module beside the view holding the seed
  and every function the view calls, for all four arrows; the view
  determines its signatures up to their tails
  ([Writing order](#writing-order)).
- **tails** — the fields and cases of each row that only business
  functions reach: what the view leaves unknown and the business module
  fills.

## The pipeline

The app is one pipeline composed with `Semigroupoid.do`
(`import QualifiedDo.Semigroupoid as Semigroupoid`): each line's output
is the next line's input, so **code order is screen order and data
order**. Every line passes the row it is fed, so the next line is fed
what the line above shows. More qualified `do` blocks put
several components over one value (none is a monad's `do`). There are
four, one per shape, each imported under a name that says how its lines
stand to one another:

```purescript
import Data.Profunctor.Row.RecordToRecord as AllOf
import Data.Profunctor.Row.RecordToVariant as AnyOf
import Data.Profunctor.Row.VariantToVariant as OneOf
import Data.Profunctor.Row.VariantToRecord as EachOf
```

| | gives a record | gives a variant |
| --- | --- | --- |
| **fed a record**: every line is fed the whole row | `AllOf.do` (`}{`): all give their fields together | `AnyOf.do` (`}[`): any one may answer, with its case |
| **fed a variant**: one line is fed, the one with the case | `EachOf.do` (`]{`): each, in its turn, gives its own fields | `OneOf.do` (`][`): the one fed answers into the one row of cases |

A merge fed a record (`AllOf.do`, `AnyOf.do`) feeds every line the
whole row. A merge fed a variant (`OneOf.do`, `EachOf.do`) feeds one
line, the one with the case. A merge that gives a record (`AllOf.do`,
`EachOf.do`) puts the row together from each line's own fields, so no
two lines give the same field; one that gives a variant passes each
line's case on, into the one row of cases its lines share.
The same four names serve on a `stepped` line and off it. A merge of one
operand is written as its line alone.

- `AllOf.do` (`}{`) — sources (`source`'s doc comment in `PUI`;
  `filePicked @"Photo"`) and **derivations**, each with the one field
  it produces. A
  derivation is a read several lines share, computed once per feed
  (`derivation @"sought" soughtSales`); the lines that read it are
  written over the row plus the field, `( lines ) # derived
  (derivation @l f)`, and the field is gone again below the bracket, so
  it is never a state field (Diner's Statystyki). The environment is never a source — the
  time, where the device is, whether it is online, the colour scheme,
  the window's size, the language: none is a field of the state. A line
  reads it beside the row (`( p $ text whereLine ) # geolocated
  @"position"`, `# timestamped @"time" clockPeriod`) and follows it, an
  emitted case carries it (`# timestamping @"time"`, `# geolocating
  @"position"`), so what the state keeps is the moment or place of
  something the user did; time measured is the same with `timed`
  and `timing`, never a count of beats folded into the state. A
  source reads nothing, so it is typed at `{}` and a merge of sources
  opens the flow; below a line that emits a field it is a compile
  error, and there a source is followed by `# supplied`, which inserts
  its field into the row (incident-report). The rule: **merge what
  writes without reading, sequence everything else** — editors and
  displays read the row, so they are lines, never operands.
- `AnyOf.do` (`}[`) — a row of interactions over what is told, each
  having the case it emits, and each case asked carrying the row the
  merge was told. The merge lists what can be asked, and the transactions
  after it name exactly the same cases: a case written twice, a transaction
  for a case nothing emits and an emitted case with no transaction are
  compile errors.
- `OneOf.do` (`][`) — one leaf per case, in the order shown, all typed
  at one row. On a `stepped` line they are the transactions, one per case
  asked, each with that case and answering into the one row of cases
  done, which the conclusions after the merge take. Every transaction in
  it is an action, opened by its progress indicator: `indeterminateLinearProgress
  # action @l f`, `f` a function from what was asked to an `Aff` of what
  was done. One that need not wait answers with `pure`, within the step
  that asked; two transactions may answer with the same case. That merge is
  where the app decides what becomes known. Off a `stepped` line they are a selector's
  options (`select @"Flight type" $ OneOf.do` over `option @"one-way
  flight"`, `option @"return flight"`), or the modals one `#
  acknowledged` closes.
- `EachOf.do` (`]{`) — the block `# folded` takes, the lines that hold
  the state, each with its case and its fields: `fold @l @c initial
  next`, one field moved by one case. A line, `stepped` or `folded`,
  has no block of
  conclusions: a `stepped` line ends in one, `capture @l` or the status
  that tells its case, however many transactions answer with that
  case. A conclusion decides nothing, so it takes no function but copy.

**A line refines, a merge re-presents.** Read a pipeline as what each
line does to what it is told. Most lines pass the row with its shape
unchanged (editors, displays, groups, panes, lists, `stepped`). A few
make it more definite: `introduced @l` and `# supplied` add a field, `#
acknowledged` drops a case, each with the user supplying what the field
or the case's absence stands for. No line goes the other way: a view
drops no field and admits no case. A merge is where a new row is stated
in terms of the old — sources produce fields, interactions produce
cases, a transaction turns one case into its outcomes, the conclusions
return the state — so a change of page or view is a merge, never a line
that narrows. A merge of sources, derivations or interactions yields
only what its operands own; it is `# supplied`, `# derived` and `#
stepped` that put the row the view carries back beside what the merge
produced.

**The one runtime rule.** A record merge — and everything built on one —
shows nothing until every field it waits for has a value, then updates
on every change. A line that shows nothing is waiting; the seed is what
gives it a value at start ([When it does not
propagate](#when-it-does-not-propagate)).

## Components

**A component states its label once, as its type argument, and the
label is the copy it draws.** `filledTextField @"First name"` captions
itself "First name" and edits the field `"First name"`; `button
@"Submit order"` draws "Submit order" and emits the case `"Submit
order"`; `snackbar @"Card charged"` shows "Card charged" and
nothing more. The state's rows carry the same labels, quoted where they
are human copy (`{ "First name" :: String }`). A quoted label cannot be
a record pun, so bind explicitly (`createPerson { "Name": name, people }
= …`); `r."Name"`, `_."Name"` and `r { "Name" = … }` work as usual in
the business module.

**The label is only the name.** A format, an example or a unit goes to
the editor's primed sibling (`filledTextField' @"Start date" { hint:
"DD.MM.YYYY" }`, `sliderLive' @"Amount" { unit: "€" }`), and a
question or a sentence is cut to the name it asks for
(`filledTextField' @"Todo" { hint: "What needs to be done?" }`,
`checkbox @"Accept the terms of service"`). A leaf takes no options
record; the few words with optional presentation have a primed sibling
taking it (`button' @"Place order" { icon: "local_cafe" }`). Its field
names belong to the component — copy a demo's call or read the header;
a guessed field fails as `TypesDoNotUnify` on the options record.

- **Editors** are lines, never merge operands; two editors writing one
  field are two lines (tip-calculator).
- **Selectors** are editors in three words: the plain word when the
  field always holds an option, `…Unpicked` when a choice is owed,
  `…Optional` when it may be left unmade. Options are leaves in a
  `OneOf.do` block, named by the selector's leaf (`option`,
  `radio`, `segment`, `tab`); they never read the state. A fact about an
  option (a room's seats) is state data, never part of its name; options
  the state rules out stay drawn and disabled, given as a function from
  the row (`select'`, in its header).
- **Displays** take a read function, not a label (`headline4 $ text
  countLine`); so does a number drawn as a bar (`linearProgress
  elapsedFraction`).
- **Interactions** emit their own case; two buttons are two cases, each
  with its own transaction, and no interaction takes a caption parameter
  to stand for two.
- **Statuses** are ephemeral and tell their case: the label is the
  copy (`snackbar @"Card charged"`). They decide nothing — the payload
  is the state, passed on untouched — and the one function a status
  takes is copy, on its primed word, which tells a line of what is now
  known instead of the label (`snackbar' @l line`). What the
  user must keep is a state field shown by a display, or a message the
  user closes (`acknowledged`); mutually exclusive outcomes are sibling
  cases, each with its teller; a run in progress is shown by the
  action's indicator; a message that stays while a case holds is a
  display under a pane.
- **A surface around editors is a group.** A card around editors is the
  sub-record it edits, `group @"Customer" $ …`, the label its field and
  heading; a plain `card` holds content that edits nothing. The app
  takes no surface: the entry is `body $ …`, never `body $ card $ …`.

**A component's type is its shape, and so is every component the app
packages itself** (checkout's `stepper @"step"`). A signature with a
bare `String`, `Maybe a` or `a` on either side is a smell: that value
belongs in a field of the row, read by a business function.

**A container with one role takes only that shape.** `cardActions`,
`menu` and `dialog` hold interactions; `chipSet` and `fieldset` hold
editors.

## Lines

An editor, a display or a line that edits nothing (a static, a `card`)
is a line as it stands. Everything else
takes a trailing word that says what it is for. What each word does is
its header ([Looking things up](#looking-things-up)); this table is the
index from the line you need to the word and a demo that writes it.

| The line | Write | Demo |
| --- | --- | --- |
| a display or a static, always there | `headlineSmall $ text orderLine` | order-form |
| an element drawn by its decorations alone | `tile @"Preset applied" identity # attrAt @"name" "title" # attrWith "style" chipFace` | color-mixer |
| a shape of a drawing, where it is and how large read from the row | `circle circleDisc # attrWith "fill" circleFill`, `circleDisc :: Shape -> { x :: Number, y :: Number, r :: Number }`; `rect occupancyBar`, `polyline` over an array of points; a group or a text moved to a point, `g >>> translatedAt @"at" $ …` | circle-drawer, floor-plan; order-dashboard |
| a shape that is part of the drawing whatever the state | `staticCircle { x: 50.0, y: 50.0, r: 47.0 } # cl "ring"`, `staticRect { … }` | restaurant-menu, floor-plan |
| a display shown in one case | `text ticketLine # inCaseAt @"serving" @"display"` | ticket-dispenser |
| an editor that exists in one case | `filledTextField @"Table" # inCaseAt @"Dine in" @"Mode"` | order-form |
| a scrolling list that shows the row just added or changed | `( orderRow # atArrayOf @"dish" @"line" tableLines ) # scrolling # revealing` | diner |
| a button that exists in one case | `button' @"Start" { icon: "play_arrow" } # providedAt @"halted" @"phase"`; over a case function, `# provided @"bookable" bookingState` | stopwatch; flight-booker |
| a button drawn but not pressable while the row says so | `iconButton' @"Dodano porcję" "add" { disabled: isLineSoldOut }` | diner |
| a list of displays rendered from the row | the list is the collection, keyed and given the read function: `ul @"number" lapRows $ li $ text lapLine`, `list @"number" punches $ listItem $ text punchLine`, `imageList @"shot" 3 albumShots $ imagePane developedShot`; under an element that is no list, `div $ ( … ) # focusArrayOf @"name" dishes` | stopwatch, punch-clock, photo-gallery; restaurant-menu |
| a list written by hand | a list over rows the business module names: `list @"note" darkroomNotes $ listItem $ textAt @"note"`, `listGroup @"figure" figures $ listGroupItem $ textAt @"line"` | photo-gallery, loan-calculator |
| a list of editors over an array the state stores | the list's `…At` form, naming the field: `dlAt @"id" @"Setlist" $ …`, `ulAt @"number" @"orders" $ li $ …`, `listAt @"zone" @"zones" $ listItem $ …`; under an element that is no list, `( … ) # focusArrayField @"at" @"runs"` | reorder, back-to-top, venue; markdown-previewer |
| a list whose items emit, the case emitted carrying the list's row with the item under a field the list names | `( tile @"Key entered" $ textAt @"key" ) # atArrayOf @"key" @"pressed" (const keyPad)`; over a stored array `# atArrayField @"key" @"cells" @"cell"`; a pickable list `listOf' @"Person picked" @"key" @"person" { selected: isSelected } entries $ text personLine` | calculator, tic-tac-toe; cells; crud, inbox |
| a structure nested in itself: a list whose items hold a list of the same kind | `folder`, a declaration of its own signed `PUI Web Folder Folder`, holding a `stepped` line whose interactions include `ulNested @"id" @"inside" @"subfolder" $ li $ AnyOf.do { button @"Remove"; defer (\_ -> folder) # edits @"Subfolder edited" }` (on the HTML floor; `… # atArrayNested @"id" @"inside" @"subfolder"` under any other element), answered on that line by `… # action @"Subfolder edited" keepSubfolder` and `… # action @"Remove" removeSubfolder`, each handed the folder with the `subfolder` beside it; `defer` from `Control.Lazy`; the row is `inside :: Array Subfolder` with `newtype Subfolder = Subfolder Folder` and its derived `Newtype` instance | folder-tree |
| a filter, a sort or a pick of a stored array, its rows edited in place | `listWithin @"title" @"movies" visibleMovies $ listItem $ … iconToggle @"Favorite" …`; the picked row's form, under no list, `( … ) # focusArrayWithin @"id" @"contacts" pickedContact` | movie-browser, todo-list; contacts |
| a projection that joins or reshapes its rows, its items edited | `( … filledIntegerField @"Qty" @"count" @"invalid" … ) # edits @"Quantity set"`, an operand of the item, `# atArrayOf @"product" @"line" cartLines`, handled by `… # action @"Quantity set" setQuantity`, which writes the edit back by key | shopping-cart |
| one item at a time, arriving as an emitted case, each shown by its key | `listItemCase @"code" @"Flight announced" $ listItem $ text flightLine`, the case passing on as it came, to `capture @"Flight announced"` and the line below; the array of them, `listArrayCase @"team" @"Goal scored" @"scores" $ listItem $ text scoreLine`, told as a field the lines below read (`text summaryLine`). Both stand after the action that answers with the case, in a line an interaction feeds, never inside `looped` | departures, incident-report (a list of what was filed, the case passing on to its modal); scoreboard (the array) |
| a value the host gives, under its field: a source | `filePicked @"Photo"`, below a line `# supplied` | incident-report |
| a line that shows a fact of the environment: no state field | `( h2 $ text whereLine ) # geolocated @"position"`; likewise `online`, `colorScheme`, `reducedMotion`, `pointer`, `viewport`, `language`; `# timeZone @"zone" # timestamped @"time" clockPeriod`, the zone re-read on each beat | here-and-now, incident-report |
| an emitted case that carries where the device was | `button @"File the report" # geolocating @"position"`, the place a field of the case | incident-report |
| a line that shows the time, or time passed: the time is not a state field | `( titleMedium $ text clockLine ) # timestamped @"time" clockPeriod`, `clockLine` typed at the line's row with `time` added; on a row of a list, the item's row | punch-clock, incident-report, here-and-now; diner |
| an emitted case stamped with the time it was emitted | `button @"Punch in" # timestamping @"time"`, handled by `… # action @"Punch in" punchIn`, the time a field of what was asked; a beat stamped is `ticks @"Clock ticked" clockPeriod # timestamping @"time"` | punch-clock, incident-report, departures; diner |
| content that waits for the user to confirm | `confirmed @"Refund a customer" $ …`, between the interactions and the actions, the action for its case among the actions; `confirmed' @l { cancel: "…" }` to caption its Cancel | cashbox, inbox; diner |
| a message the user must close | `( modal @"Total missing" $ … ) # acknowledged`; several, one modal per case, `( OneOf.do { modal @"Station offline" $ …; modal @"Station under maintenance" $ … } ) # acknowledged` | order-form, incident-report, weather |
| a notice, then the flow goes on | `( OneOf.do { modal @"Weather warning" $ …; modal @"Heat warning" $ … } ) # continued asForecast`, `asForecast :: [ "Heat warning" :: Report, "Weather warning" :: Report ] -> [ "Forecast fetched" :: Report ]`; one modal alone for one case | weather |
| the `stepped` line, one line of the body | `( Semigroupoid.do { button @"Count"; indeterminateLinearProgress # action @"Count" increment; capture @"Counted" } ) # stepped`; several interactions and actions are an `AnyOf.do` and a `OneOf.do` inside it, the dialogs between, and the line ends in one conclusion | counter; crud, cashbox |
| an emitted case answered with what is known next | `… # action @"Add" addTodo`, `addTodo :: Todos -> Aff [ "Todo added" :: Todos ]`, handed what its button was told and answering `pure $ ."Todo added" $ …`, then `capture @"Todo added"` | todo-list, counter |
| an emitted case that carries more than the state | `… # action @"Person picked" pick`, `pick :: Picked -> Aff [ "Catalogue changed" :: Catalogue ]`, `Picked` the catalogue with the picked `person` beside it | crud, inbox, cells |
| several transactions answering with one case | `pick`, `createPerson`, `updatePerson` and `deletePerson` each answer `."Catalogue changed"`, concluded once by `capture @"Catalogue changed"`; each is typed at that one case, `Aff [ "Catalogue changed" :: Catalogue ]` | crud, shopping-cart, inbox |
| an emitted case carrying where the pointer was | `onClickedXY @"Canvas clicked" @"at" $ …`, handled by `… # action @"Canvas clicked" clickCanvas`, `clickCanvas :: Pointed -> Aff [ "Canvas changed" :: Canvas ]`; on one shape of a drawing, `g $ onClickedXY @"Table grabbed" @"from" $ …` inside the collection that draws it | circle-drawer; floor-plan |
| something pressed, carried and let go: a drag | `dragged @"Table grabbed" @"by" $ …`, after the press that emits its case and before the actions, its content what is shown while the pointer is down (an outline at `landingSpot`), handled by `… # action @"Table grabbed" dropTable`, `dropTable :: Carried -> Aff [ "Hall changed" :: Hall ]`, `by` how far it was carried | floor-plan |
| a constant replacing the state whole | `… # action @"New game" startOver`, `startOver _ = pure $ ."Game changed" openingPosition`, then `capture @"Game changed"` | tic-tac-toe, quiz |
| a `stepped` line that exists in one case | `( … ) # stepped # inCaseAt @"watching" @"phase"` | ticker |
| an interaction inside an item of a list's item | `( listOfAt' @"Pozycja wydana" @"dish" @"lines" @"line" { selected: isPlated } ticketItem )` inside `# atArrayOf @"number" @"ticket" ticketsPage`, handled by `… # action @"Pozycja wydana" plateDish`: the case emitted carries the ticket, and in it the line | diner |
| a line that shows time measured: what has run since a moment the state keeps | `( displaySmall $ text elapsedLine ) # timed @"time" tickPeriod`, `time :: { ms :: Number }` the time run since the page opened, `{ ms: 0.0 }` in a seed that moment | stopwatch, timer |
| an emitted case stamped with the time run, to measure from | `button' @"Lap" { icon: "flag" } # timing @"time"`, handled by `… # action @"Lap" recordLap` | stopwatch, timer |
| an edit with consequences: the edit leaves as a case | `( Semigroupoid.do { filledTextField @"Surname prefix" # edits @"Surname prefix edited"; indeterminateLinearProgress # action @"Surname prefix edited" filterChanged; capture @"Filter applied" } ) # stepped`; beside other interactions, in their merge, and stamped like any emitted case (`sliderLive @"Duration" # edits @"Duration changed" # timing @"time"`) | crud, temperature-converter, auction; timer, circle-drawer |
| a case emitted periodically | `ticks @"Clock ticked" tickPeriod` | ticker, order-dashboard |
| an outcome told that changes nothing, beside transactions that change the state | `snackbar @"Order submitted" # acknowledged` after the actions and before the line's `capture`: the case is told and ends there | order-form, espresso-bar |
| outcomes concluded differently: a `stepped` line each | `( … working # action @"Book the table" bookTable; reports @"Table booked" bookedLine ) # stepped`, then `( … working # action @"Book another table" startAnother; capture @"Booking cleared" ) # stepped`; one transaction answers into one conclusion, so an interaction whose outcome is told only sometimes is two, each provided in its case (`ticks @"Hold ran out" … # provided @"ending" holdStage`) | table-booking, ticket-desk, taxi-line |
| a state held by folds instead of a loop and a seed | `( … ) # folded ( fold @"balance" @"Cash moved" openedBalance moved ) # closed`: the field starts at `openedBalance` and each case moves it by `moved :: Number -> Number -> Number`; several fields, `EachOf.do`, a fold each | cashbox, door-tally |
| an effect on the line after its button | `indeterminateCircularProgress # action @"Charge card" chargeFlaky`, then `snackbar @"Card charged"` | payment, ticker |
| an effect whose outcome needs no telling | `… # action @"Shuffle" shuffleSetlist`, then `capture @"Setlist reordered"` | reorder, password-generator |
| an outcome told with a line of what is now known | `snackbar' @"Quote fetched" quoteLine`, `quoteLine` a read function of the state | no demo; each vocabulary's header |
| an effect that needs more than the state | its case carries it: `listOf' @"Forecast requested" @"request" @"requested" … forecastRequests $ text cityLine`, then `… # action @"Forecast requested" fetchReport`, `fetchReport :: Requested -> Aff [ "Forecast fetched" :: Bulletin, … ]` | weather |
| an effect whose outcome is told | `… # action @"Receipt" printReceipt`, answering `."Receipt printed"`, then `snackbar @"Receipt printed"`; an action with two outcomes answers with either case of the row (`submitOrder` with `."Order submitted"` or `."Total missing"`) and each is told on its line (`( modal @"Total missing" $ … ) # acknowledged`, then `snackbar @"Order submitted"`) | order-form |
| the load before `looped`: the feed asks, an action answers | `( Semigroupoid.do { feeds @"Form opened"; indeterminateLinearProgress # action @"Form opened" loadOrder; snackbar @"Order loaded" } )`, a line above `looped`, `loadOrder :: {} -> Aff [ "Order loaded" :: Order ]` | order-form, diner |
| nothing inside `looped` on screen until the load lands | `( … ) # looped # awaited` | diner |

Facts the table cannot hold:

- A pane's content, a list's item and `confirmed`'s content emit
  the row they are fed. An editor inside a pane edits the state; an
  editor inside a list of displays (`list`, `ul`, `focusArrayOf`) or inside a `tile` is a
  mistake the compiler cannot see — its edits go nowhere. An editor over
  a selection of a stored array is the item of `listWithin` or `focusArrayWithin`; one whose
  edits must leave a projection that joins or reshapes its rows stands
  under `edits @l` in an `atArrayOf` item, its transaction writing the
  edit back by key (shopping-cart's quantity).
- Nothing is discarded: a chain whose output is not the state
  (departures' board, a `listItemCase` stream) ends the `do` block,
  and what feeds it is an interaction (`ticks`), not a loop.
- An edit with consequences is an emitted case (`# edits @l`), and its
  transaction runs once, on that edit. No function runs on every change,
  so an invariant another transaction can break is kept by that
  transaction too: crud's `filterChanged` lets go of a pick the filter
  hides, and `updatePerson`, which can move the picked person out of the
  filter, ends with it.
- A line of interactions, transactions and conclusions without `# stepped`
  compiles: its conclusions emit rows. It answers no feed, so the
  lines below it and `looped` stay blank until its first emitted case
  ([When it does not propagate](#when-it-does-not-propagate)).
- A transaction's line names only the case it was asked (`action @l f`);
  what it answers with is in its `Aff`'s signature, the one row of
  cases every transaction of its merge shares. An `Aff` that throws
  emits nothing and warns in the console, so a failure the user must
  see is an outcome case.
- Every action is opened by a progress indicator, and an indicator
  keeps its place on the page while nothing runs: where a merge's
  indicators would push a row of buttons apart, the interactions stand in a
  container of their own above the transactions (Diner's `pager`).
- How sure the business must be that the user read something is a
  business decision: a readout, then a toast, then a banner, then a
  dialog the user must answer. Escalate by choosing the stronger
  component; where outcomes differ in weight, route them apart (cashbox
  confirms outgoing money and posts incoming money straight to the
  balance).

## App shape

An app is one cycle through the four shapes — known, told, asked, done
and known again — tied once by `# looped # with` its seed and ended by
`# closed`:

```purescript
Semigroupoid.do
  headline4 $ text countLine                  -- }{ a display: shows the row and passes it on
  filledTextField @"Name"                     -- }{ an editor: edits its field and passes the row on
  ( Semigroupoid.do                           -- the `stepped` line, one line of the body
    AnyOf.do                                  -- }[ every interaction and pane: what can be asked
      button @"Create"
      listOf' @"Person picked" …
    OneOf.do                                  -- ][ the transactions, one per case asked: what becomes known
      indeterminateLinearProgress # action @"Create" createPerson       -- answers with `pure`, from what its button was told
      indeterminateLinearProgress # action @"Person picked" pick        -- an emitted case carrying more than the state
    capture @"Catalogue changed" ) # stepped   -- ]{ the conclusion: the case done, told or not
# looped # with freshCatalogue # closed
```

- The `stepped` line — interactions, transactions (its dialogs, then
  its actions), conclusions — is one line of the body, closed by `# stepped`; an app has **one
  `looped`**, and no form keeps a `# looped` of its own. A body may hold
  several `stepped` lines, each where its buttons are, and displays or
  editors below them.
- What is asked carries what its interaction was told, and its transaction
  answers from it with what is known next, the whole state, under a
  case of the row its merge's transactions share. The last answer wins: an
  action answers with the state it was handed, changed, so an edit made
  while it ran is overwritten (order-form's estimate).
- `# looped # with freshCount` closes the loop; `# with invitation`
  closes a flow with no loop of its own (potluck). A forgotten seed is a compile error
  at `body` naming the missing fields. A load before `looped` is a line
  of its own above it: `feeds @l`, the request the feed itself asks,
  the action that answers it, and the status or `capture` that concludes
  its outcome; the outcome's payload is the state `looped` loops, so that `looped`
  takes no seed (order-form). `feeds @l` asks at every feed, so it
  stands only above `looped`: inside it, every conclusion would ask it
  again.
- `# closed` is the app's last word: `body` takes an application with
  nothing left to supply and nothing left to hear, as a program is an
  `Effect Unit`. It lets a **record** go — the state after `looped`, the
  row a flow with no `looped` ends in (`# with invitation # closed`, potluck) —
  and takes nothing else, so a case that would leave the app
  unheard is a compile error at `closed`: handle and conclude it on a
  `stepped` line, or end it with `# acknowledged`. An app whose last line already ends every
  case takes no `# closed` (flight-booker's `( modal @"Book" $ … ) #
  acknowledged`, incident-report).
- **An application fed more than once is headed by a cue.** `body` feeds
  its application once, at the start. One that starts again on an
  occasion of the host is entered by `mounted` instead, the occasion
  written at its head with the case it emits, and captured: `mounted $
  windowFocused @"Looked at" >>> capture @"Looked at" >>> ( … ) #
  closed`, several occasions as a `OneOf.do` block of cues emitting one
  case (`pageReady`, `pageShown`, `windowFocused`, `sentinel @l div`).
  Each cue feeds the application `{}` again: a line with no state reads its facts again, a
  load runs again and lands on `looped` after it, replacing its state,
  and `# with freshCount` answers with its seed, so a seeded application
  starts over. A cue stands only at the head; inside `looped`, time and
  occasions are emitted cases (`ticks`) and facts (`timestamped`).
- **A form is the exception to the loop.** When nothing in the business
  module writes into a field — no load, transaction or normalizer touches it,
  and every editor exists unconditionally — the form needs no `looped` and
  no seed: each editor is followed by `# introduced @l init`, its label
  written again, `init` a function of the row the editors above it have
  built (signup-form). Displays, panes and the action follow below; edits
  flow down the page only. A field the business module writes, or one under a
  pane, is state in a `looped` row.

| Shape | Demos |
| --- | --- |
| the smallest loop: display, button, transaction, conclusion | counter |
| a load before `looped`, a form, interactions, actions, statuses | order-form (all four shapes) |
| a loop plus fixed payloads | cashbox, inbox, tic-tac-toe, shopping-cart |
| a fixed grid or canvas fed as data, updated in place | cells, circle-drawer, tic-tac-toe, calculator |
| a drawing whose shapes are pressed and dragged | floor-plan |
| collections | todo-list, shopping-cart, reorder, potluck, venue, contacts, diner |
| a structure nested in itself, as deep as its data | folder-tree |
| several `stepped` lines, each where its buttons are | todo-list, contacts, diner, ticker |
| panes over one case function | quiz, tic-tac-toe, potluck |
| effects and time | password-generator, stopwatch, timer, weather |
| structure that varies with the data | markdown-previewer |
| no design system at all | restaurant-menu, hello-world |
| a `looped` fed from upstream, no seed of its own | order-form |
| an action that retries until it succeeds | payment (`chargeFlaky`) |
| a running maximum, a wizard's step, a counter: state fields | auction (`action @"Bid changed" raiseTop`), checkout (`stepper @"step"`), ticket-dispenser |
| a reusable sub-form over a sub-record; an emitted case intercepted by a dialog | parcel (`group @"Address" addressForm`), cashbox |
| a keyed stream of emitted cases | departures and incident-report (`listItemCase`), scoreboard (`listArrayCase`) |
| facts read again each time the window is focused | at-a-glance (`windowFocused`) |
| a load run again on each return (`pageShown`), with no state; landing on `looped` | fresh-on-return; back-to-saved |
| a load run each time an element scrolls into view | back-to-top (`sentinel div`) |
| each tick of a clock landing on the state | order-dashboard (`ticks @"Orders arrived" tickPeriod`, `action @"Orders arrived" ordersArrive`, `capture @"Orders received"`, one `stepped` line inside `looped`) |

## Conditional visibility

- A component that exists only sometimes is a pane over a case,
  never a predicate in the view and never a `Maybe`: `inCase` for
  displays and editors, `provided` for an interaction. A variant the state
  stores is named by case and field (`# providedAt @"halted" @"phase"`,
  `# inCaseAt @"return flight" @"Flight type"`); a variant derived from the
  state has one case function naming every case, each pane naming its own (`# provided
  @"asking" quizPhase`), so two panes over one case function are never both
  on screen. A case carries a payload only where the business needs
  one; what a pane shows, its read functions read from the state.
- A `Maybe` is two cases left unnamed: name them (`[
  estimated :: { km, to }, unknown :: {} ]`). `Maybe` stays below the
  UI, converted by a case function.
- An editor that exists in one mode is `# inCase` over a field of the
  state, never an editor of the case's payload, its edits written back
  into the case by hand. A choice whose cases each carry their
  own fields is a selector field and those fields side by side in the
  state, each field's editor in its case (order-form's `tabBar @"Mode"`,
  then `# inCaseAt @"Dine in" @"Mode"` on the table); what was typed in
  one case is still there after switching back.
- `clWhen` toggles a class for styling, not existence.

## Modals

A dialog is a transaction on the `stepped` line between the interactions
and the actions, naming the one case it intercepts; every other
case passes through untouched, and a modal is never a state field. The
three words are in the [Lines](#lines) table: `confirmed @l` re-emits
its case with the content's row, handled like any emitted case, its
Cancel consuming it; `( modal @l $ … ) # acknowledged` ends the case
there whichever way the dialog closes; `( modal @l $ … ) # continued
exit` lets it go on as the case `exit` names, and nothing goes on if
closed another way. Either word may follow a `OneOf.do` block of modals,
one per case, ending or continuing each (weather). The bare `dialog`
ocular remains for a dialog built by hand: it opens when fed and closes
when its content emits. A drawer feeds its navigation and its content
the same row; the navigation's pick is handled on a `stepped` line of
its own (photo-gallery).

A drag is the same transaction, decided by the pointer instead of a
button: `dragged @l @p $ …` stands where a dialog would, after the press
that emits case `l` (`onClickedXY @l`), and re-emits the case when the
pointer is let go, with how far it was carried under field `p`; Escape
consumes the case as a Cancel does. Its content is what is shown while
the pointer is down, read from the case's row by read functions like any
display (floor-plan's outline, at `landingSpot`, red where `isBlocked`).
Nothing is stored during a drag: what was pressed and how far it went is
all its action is handed, and a press let go at once is a drag by
nothing, which the action reads as a pick. Inside a drawing the
confirmation stands in the `svg` with the shapes that open it, and the
`svg` is then one operand of the interactions' merge.

## Collections

- **Keyed and kept.** A collection renders one item per row,
  identified by a key field of the row, so rows need an id field. An
  item whose key survives a change is updated in place and keeps its
  focus and local state; a reordered list moves items with their
  keys. An array the state stores is named, not projected (`atArrayField
  @"key" @"cells" @"cell"`, `focusArrayField @"id" @"Setlist"`, `listOfAt @l @k
  @"messages" @"message"`); a fixed catalogue is given through the
  projection argument (`# atArrayOf @"key" @"pressed" (const keyPad)`).
- **A list is the collection.** Where the vocabulary has a list, the
  list takes the key and leads its line, and its type says its rows
  are an `Array`: with a read function for rows only shown (`ul
  @"number" lapRows $ li $ …`, `list @"day" tradingDays $ listItem $ …`),
  and in its `…At` form with the field that holds them, for rows that
  are edited (`ulAt @"number" @"orders" $ li $ …`, `table $ tbodyAt
  @"pair" @"rates" $ tr $ …`, `listAt @"zone" @"zones" $ listItem $ …`).
  These are the HTML floor's `ul`, `ol`, `dl` and `tbody`, Material's
  `list` and `imageList`, Bootstrap's `listGroup`. Material's `list`
  has the other forms too: `listWithin` (a selection edited in place),
  `listArray` (under the `group` of its field), `listItemCase` and
  `listArrayCase` (items arriving one at a time). A list written by
  hand is the same word over rows the business module names
  (`darkroomNotes`). Under any other element, a `div`, a data table's
  body, a frame of your own, the collection is the trailing word
  (`div $ ( … ) # focusArrayField @"id" @"zones"`).
- **An item's emitted case carries the item.** An emitting collection
  takes one more label, the field its item goes under: what is
  asked is the row the collection was told with that item beside it
  (`@"pressed"`, `@"message"`), so a transaction reads the item and
  looks nothing up by key. Collections nest the same way (cells' `row`
  holding its `cell`; diner's `ticket` holding its `line`).
- **Fixed structure** (grids, canvases) is fed as data through
  `focusArrayOf`, each item's attributes computed with `attrWith` and a
  drawing's shapes drawn by their read functions. A collection stands
  where it is written, its items between the lines before and after it;
  an element of its own is for what the design wants around them (`g $
  ( … ) # atArrayOf @"number" @"table" hallTables`, floor-plan).
  **Structure that varies with the data** is data too: a projection
  gives each part a kind, a variant, and a pane per case shows it (`( h1
  $ … ) # inCaseAt @"h1" @"kind"`, markdown-previewer: a document
  projected to blocks and runs), so an edit re-feeds what changed and
  rebuilds nothing.
- **Editing in place and joint choice** are one form, the collection
  fed the array itself under the labelled group of its field: the list
  (`group @"Guests" $ listArray @"name" $ listItem $ …`, potluck), or
  `focusArray @"id"` where the rows stand in no list (`group @"Opening
  hours" $ dataTable … ( dataRow … # focusArray @"day" )`, venue). The whole array comes back once
  every item has answered — at once
  for editors, after every choice for selectors still unpicked. An
  item cannot change its own key; add, remove and reorder are
  sibling lines over the enclosing state.
- **A selection edited in place** is `listWithin`, or `focusArrayWithin` under no list: the rows a
  function of the business module selects from a stored array — a filter, a sort, the
  one picked row — are the items, and every edit is written back
  where its key is stored. The function chooses and orders stored rows;
  it cannot reshape one.
- **A structure nested in itself** — folders in folders, replies to
  replies — is a component that names itself: a declaration of its
  own, signed at its row (`folder :: PUI Web Folder Folder`), whose
  `stepped` line holds, among its interactions, the collection of its
  own kind: `( li $ AnyOf.do { button @"Remove"; defer (\_ -> folder) #
  edits @"Subfolder edited" } ) # atArrayNested @"id" @"inside"
  @"subfolder"` (`defer` from `Control.Lazy`). Each level is closed
  where it stands: what an item asks — that it changed, that it be
  removed — is answered by the transactions of that line, handed the
  folder with the `subfolder` beside it, and the level emits its own
  row, which the level above hears as its item's edit. So a folder is
  removed by the folder that holds it, and the root, held by nothing,
  has no such button. Each level is built when it is fed, so the page
  goes as deep as the data. The self-reference stands only there, as
  the item of the collection: anywhere else it is built again while it
  is being built, and the page never appears. The row contains itself,
  which PureScript writes as a newtype over the row (`newtype Subfolder
  = Subfolder Folder`, with `derive instance Newtype Subfolder _`); the
  business module wraps and unwraps, the view never does. Keys tell the
  items of one array apart, so a row moved to another parent is a new
  item there.
- An item whose content reads several things names that reading
  once, in a read function typed at the item row (`attrWith "style"
  cellFace`, tic-tac-toe).

## View module and business module

- **The view module** (`<Suffix>.purs`, module `<App>.<Suffix>`) exports
  the one entry function and keeps UI functions that span several lines
  (an `each` builder, a reusable sub-form). It imports the
  design system, the library's words and the business module. A view
  too long to read as one declaration splits into submodules
  `<App>.<Suffix>.<Part>` in `<Suffix>/<Part>.purs` (diner's
  `Diner.View.Hall`), each signed over the business module's synonyms (`hall
  :: PUI Web Diner Diner`). Components the app draws the same way in
  several places, reading nothing of the state, are the app's own design
  system, `<App>.Design` in `Design.purs`: phrases over the vocabulary's
  words, never a leaf built from a bare element, importing no
  business module.
- **The business module** (`<App>.purs`, module `<App>`) exports
  exactly the names the view imports — seed, periods, fixed payloads,
  read functions, parsers, case functions, transaction functions — and
  nothing a view line does not type. It imports only the domain
  (`Prelude`, plain data modules, `Effect`, `Aff`, `Data.Variant.Case`),
  never `PUI`, `PUI.Web.*`, a design-system module or the merges. Its
  signatures are what the view reports ([Writing order](#writing-order)).
  A stand-in server is a module of its own beside it, imported like any
  domain module; its module-level state is the one fake in the app,
  named as such.
- The view hands the business module only arguments called on data
  and never runs an effect at the entry.
- An action takes its button's case and names nothing else on its line
  (`action @"Submit order" submitOrder`); the cases it answers with are
  its `Aff`'s (`submitOrder :: Order -> Aff Done`, `Done` the row of its
  merge, `"Total missing" :: {}` and `"Order submitted" :: Order` among
  its cases), and each is
  concluded or closed after it. It is
  opened by its progress indicator, which takes the run's `started` and
  `ended` and nothing else; it stands after the interactions, on the line
  after its button or in the `OneOf.do` block beside the other
  transactions. No
  word passes an emitted case around a component.
- A run needs no "busy" in the state. A clicked button is unavailable
  for 300 ms, so the second click of an accidental double click emits
  no case, and for as long as the action its click started is running, so
  a second click cannot send it twice; the indicator shows for as long as any run is
  out. An action asked again while it runs lets both runs answer, and
  the last answer back wins: under a cue that returns faster than its
  load, the slower answer lands last.
- Design-system twins are two view modules over one business module,
  so anything that would differ between twins is view by definition. An
  app with no business functions (hello-world) is a single view module.

## Code style

The contract for application code. Each rule is strict: code that
breaks one is wrong even if it compiles and runs.

**The anchor invariant.** Every view line names exactly one anchor, in
the anchor's own position, and the anchor says what the line is: a
**field** (the type argument of an editor, selector or group), a
**case** (the type argument of an interaction, pane or status), a **read
function** (the positional argument of a display), or **nothing**
(a line that edits nothing, like `card`; a static's text is a value,
not an anchor). So every leaf reads
as a noun phrase — word, anchor, positional arguments:

```purescript
snackbar  @"Card charged"                      -- the "Card charged" snackbar
ticks     @"Clock ticked" tickPeriod           -- the "Clock ticked" interaction, beating every tickPeriod
button'   @"Sign up" { icon: "person_add" }    -- the record: optional presentation
```

- **A field is named, never picked.** A line that reads a stored field
  names it by its label in the word's own slot (`textAt @"title"`,
  `translatedAt @"at"`, `# providedAt @"halted" @"phase"`, `# atArrayField
  @"key" @"cells" @"cell"`);
  the function form of each of these words is for what is derived, named
  in the business module. No view contains `_.`.
- **A view writes no row.** The state's row, a case function's cases, a
  projection's item row and a payload are for the business module's
  signatures to state. Of a transaction's outcomes the view writes
  nothing on the transaction's line: the conclusions name the cases, the
  signature their rows.
- **A record never holds an anchor or a required value**: only optional
  presentation on a primed word, or two same-typed values a positional
  pair could swap (`drawer { title: "Darkroom", subtitle: "…" }`). Two
  value types from the library appear in rows like `Number` does: the
  bounded quantity `{ current, min, max, step }` and the duration `{ ms
  :: Number }`.

### Layout

- **No comments in view code; business code is commented.** Each type
  and function of the business module carries a `-- |` comment stating
  the rule it implements in the domain's terms, never the screen that
  shows it.
- **The architecture reads off the pipeline**: a load, if any, before
  `looped`; inside it, lines in screen order — editors, displays, and each
  `stepped` line where its buttons are, its interactions (`}[`), then
  its transactions (`][`: its dialogs, then its actions), then its
  conclusions (`]{`);
  `looped` closing them. No registries, config objects or reflective
  assembly.
- **A line leads with what is drawn, via `$`, and trails with what
  draws nothing, via `#`**; a decoration rides its element. How lines break,
  indent and import is [Formatting](#formatting).

### Types and values

- **The state is declared once, in the business module.** The seed's
  signature is the state's row; every other row is the signature of the
  function that brings it — a case function's cases, an action's
  outcomes, a projection's item row. What no signature states is not in the
  state: a field only the business needs is derived (inbox computes the
  next id from `messages`) or stored like any other field
  (circle-drawer's undo stacks are in its seed).
- **No nominal types in UI.** A row at any of the four positions holds
  records, variants,
  `String`/`Number`/`Int` and `Array` — nothing else; `{}` for an empty
  payload, never `Unit`. A recursive type (cells' `Expr`) or an
  ecosystem API (`Aff`, `Either`) lives below the UI, entering only
  through business functions. The one exception is a row nested in its
  own kind, which the language types only as a newtype over the row:
  it stands in the row as the items of the array `atArrayNested` names,
  and nowhere else (folder-tree's `Subfolder`).
- **Name a shared row with a `type` synonym**, in business language
  (`Trip`, never `Model` or `State`); export a synonym an exported
  signature uses.
- **No `Maybe` in the state**: name the two cases (`selected :: [ picked
  :: { index :: Int }, none :: {} ]`).
- **No `Boolean` unless a Boolean editor edits it** (`toggleSwitch`,
  `iconToggle`). A flag nobody edits is a phase with two cases (`phase
  :: [ halted :: {}, timing :: {} ]`); a styling test is a named
  predicate (`clWhen isCompleted "todo-done"`).
- **Names say what, in business language.** Role names sit on values
  and functions, never on types (`with plannedTrip`); no lifecycle words
  (`initial`, `default`, `seed`); the entry function is named after the
  app, never `main`.
- **Business values are state data, not UI literals.** A value the
  business owns rides the row (a slider's bounds come from the seed);
  what stays constant — a tick period, a fixed payload, the seed — is a
  named value in the business module. UI code keeps only presentation:
  labels, icons, styles, structure, layout numbers (`{ columns: 80,
  rows: 3 }`).
- **Copy is a function, not a field.** A display's text comes from a
  read function in the business module, unit-testable (`countLine {
  counted: 3 } == "3"`). A whole line is one function, glue included —
  never several leaves with `staticText` between them, never a formatter
  in the view. A field shown as stored names the field (`textAt
  @"title"`). A field of the state exists because the business needs it,
  never because a display wanted a `String`. A read several lines share is
  neither a field nor copy: it is derived once beside the row (`# derived
  (derivation @"sought" soughtSales)`) and read by label inside.
- **Fixed copy is static or constant.** A **static** is on screen
  regardless of data — a heading, a note, a caption — and is a value,
  never a label: `staticText "Hours"`, written first over what it
  introduces (`headline4 $ staticText "Create account"`; inside one
  element, `label $ Semigroupoid.do { staticText "°C "; input @"Celsius"
  "text" }`). A separator is written the same way and shows itself only
  between things (`divider $ slider @"Attendees" # inCaseAt @"chosen"
  @"Room"`). A static inside a pane is still a static (`staticText
  "Error" # inCaseAt @"faulty" @"condition"`) — a read function that
  ignores its row is a static in the wrong module. A **constant** shows
  only through data — a sentence's glue, a business value in a line —
  and lives in the read function that reads it. Text that *is* data (a
  parsed markdown run) is `staticText` too.
- **A label is read back, never restated.** A line that shows a case
  label reads it with `caseText` from `Data.Variant.Case`, adapting at
  most its letter case (`"Paying by " <> toLower (caseText
  r."Method")`); grammar a sentence needs lives in its read function,
  never in the label. A `match` that only echoes its labels is the label
  restated; a map that does real work stays a named read function. An
  affix the option shows is part of its copy (`radio @"15 min"`).
- **Emitted cases carry data, never UI copy** — a reason is a case of its own.

### Business functions

- **The signature is the hint with its tails filled**
  ([Writing order](#writing-order)): the row the line is fed, closed,
  never narrowed to the fields the body reads, never opened with a
  tail, never coerced at the call site. A name two lines call at
  different rows is the one case for a `forall`: generalize to the
  fields both rows share. Private helpers no view line types are free
  to be general (flight-booker's `dateKey`).
- **Update the row you are given**, never build a literal (`increment m
  = pure $ ."Counted" $ m { counted = m.counted + 1 }`). A preset is a field update, even
  one that reads nothing (`beginTiming sw = sw { phase = .timing {} }`);
  a constant replaces the state only as a whole, answered by a transaction
  that reads nothing (`startOver _ = pure $ ."Game changed"
  openingPosition`, tic-tac-toe).
- **Where an interaction is told more than the state, that row is the
  state's row, opened.** Write the state as a row synonym with a tail and both types
  over it (`type TallyRow r = ( … | r )`, `type Tally = { | TallyRow ()
  }`, `type Pressed = { | TallyRow ( pressed :: Key ) }`); the transaction
  reads what was added and lets it go with `pick`, from
  `Record.Extra`, which gives what is known out of what was asked
  (`pressKey asked@{ pressed: { key } } = pure $
  ."Key pressed" $ press key (pick asked)`). A small state is as well
  rebuilt (`openMessage { message, messages } = pure $ ."Message read"
  $ { messages: … }`).
- **One record per business function.** Records that travel together
  are one row. A transaction is no exception: `action @l f` hands `f`
  what was asked — what its interaction was told, the state with
  whatever the view added beside it — and `f` returns what is known
  next, the state under the case that says what was done (`addTodo ::
  Todos -> Aff [ "Todo added" :: Todos ]`, `chargeFlaky :: Order -> Aff
  [ "Card charged" :: Order ]`); a fixed payload is baked into its
  transaction. The case is told by its status, or taken by `capture @l`
  where nothing needs telling. A conclusion computes nothing, so a
  transaction whose outcome starts over answers with the state to start from
  (table-booking's `startAnother` answers `blankBooking` under
  `"Booking cleared"`).
- **A transaction function that need not wait is `pure`.** A pure business
  function is a transaction function once its result is wrapped in its case and in `pure`
  (`increment m = pure $ ."Counted" $ …`); nothing else of `Aff` enters
  the business module until an effect does. A pure step two transactions
  share stays a private pure function they both call (crud's
  `refiltered`, under `filterChanged` and `updatePerson`).
- **A case says what was done, in the past tense, and is shared by the
  transactions that do it.** `"Catalogue changed"` is one case for
  picking, creating, updating and deleting a person, concluded once: a
  `stepped` line has one conclusion, so the transactions of its merge
  answer with one case. A transaction whose outcome is told, or told
  differently, answers with a case of its own on a line of its own
  (table-booking's `"Table booked"`), or its case ends at `#
  acknowledged`. A row of one case is written out in each signature
  (`pick :: Picked -> Aff [ "Catalogue changed" :: Catalogue ]`); a row
  of several, where a case ends at `# acknowledged`, is named once as a
  synonym and every transaction of the merge typed at it (order-form's
  `submitOrder :: Order -> Aff Done`).
- **A status only after an effect.** A transaction that answers with
  `pure` is concluded silently, by `capture @l`: the screen already shows its
  result. A status tells its case;
  a line of what is now known is the primed status's read function. A
  value the user must keep is a state field or what an `acknowledged`
  dialog shows; a reason is a sibling case.
- **A transaction carries no field it does not touch.** Group buttons into
  `stepped` lines by the fields their transactions touch (circle-drawer
  keeps undo and redo apart from the canvas click). An identity
  transaction means what was asked never belonged in the state: show it
  with a display instead.
- **Lossy conversions live in the business module**: a normalization that loses
  information is the transaction of the edit that calls for it (crud's
  `action @"Surname prefix edited" filterChanged`), never hidden inside the
  component.
- **No dispatcher.** A function that only `match`es the cases asked has no
  place: each case is its own transaction line, its transaction function a
  named business function.

### Wiring

- **Speak the vocabulary; never import the ecosystem's
  `Data.Profunctor`.** Every reshaping an app needs has a home in a
  word's own argument (`focusArrayOf @l rowsOf`, `action @l f`). A shape none fits is a gap
  to report, not a reason to reach below the vocabulary.
- **State lives in the row.** No FFI stashes, module-level mutable
  references, DOM reads, window globals or hidden loops beside `looped`: a
  running maximum, a wizard's step, a counter are state fields.
- **Lean on the design system; write no custom layout.** A styled flex,
  border or margin wrapper is a smell; an unstyled `div` keeping a
  line's parts together is fine. Custom style is for data-driven
  graphics only. A surface is stated once (`elevation* $ card $` stacks
  two shadows).

## Writing order

**The view determines the business module's signatures up to their
tails.** Every view
line names what it needs and the labels it binds, so a view written
with a typed hole for every value it would import compiles to a list of
those values with their types: which share a row, what each returns,
every field and case the lines name — and, as an unknown, the rest of
each row, its tail. The tails are the business's to choose: many
fillings fit one view, and the business module is where one is chosen.
Write the view first and the business module to that list.

With the watch build running ([building.md](building.md)):

1. **Write the view**, each line naming its anchors. Labels need no
   hole; every other value — a read function, a transaction function, a
   case function, the seed — starts as a typed hole, any name
   after `?` (`text ?countLine`; `… # action @"Count" ?increment`; `#
   looped # with ?freshCount # closed`). A hole fails the build by
   design.
2. **Read the holes.** The compiler reports one declaration's holes per
   build, each at its full inferred type, and a last message lists them
   all with one numbering of the unknowns across them. Counter's three:

   ```
   countLine   :: Record t0 -> String
   increment   :: Record t0
                  -> Aff
                       [ "Counted" :: Record t0
                       ]
   freshCount  :: Record t0
   ```

   The view fixed that the three share one row (`t0` everywhere), that
   the read function returns a `String` and the transaction function an `Aff` of the
   row under `"Counted"`, the case the conclusion after it names; it
   named no field, so the whole row is the tail. A transaction function's hint is
   the whole row of cases its merge answers into, one case per
   conclusion after it. A label on a line puts its
   field in the row: temperature-converter's two editors make every
   hint `{ "Celsius" :: String, "Fahrenheit" :: String | t0 }`. Inbox's,
   abridged:

   ```
   openMessage  :: { message :: { id :: t0 | t1 }, messages :: Array { id :: t0 | t1 } | t2 }
                   -> Aff [ "Mailbox changed" :: { messages :: … | t2 }, "Message read" :: …, "Messages sorted" :: … ]
   inboxState   :: { messages :: … | t2 } -> [ empty :: t3 | t4 ]
   ```

   — what is asked is the state's row with the picked `message` beside
   it, a message being whatever the list's rows are (`t0`, `t1` twice),
   and the transaction function returns the state without it, under any of the three
   cases the merge's conclusions take; `inboxState` returns a variant with an `empty` case
   because `inCase @"empty" inboxState` says so, and stopwatch's
   `providedAt @"halted" @"phase"` puts `phase :: [ halted :: t2 | t3 ]`
   in its state the same way.
3. **Write the signatures down: the hint with its tails filled.** Fill
   each unknown once, and the same everywhere it appears: counter's `t0`
   is `counted :: Int`, so the state is `{ counted :: Int }` — named
   once, `type Count = { counted :: Int }` — and `countLine :: Count ->
   String`, `increment :: Count -> Aff [ "Counted" :: Count ]`,
   `freshCount :: Count`. Close
   every row: a filled tail adds the fields and cases only business
   functions reach, and the result is the row the line is fed. Do not
   narrow it to the fields the body reads and do not leave a tail open.
   A name reported at two different rows is the one case for a
   `forall`. A row named through a `type` synonym is the same row: the
   check expands it. From then on the compiler checks the view against
   the signatures.
4. **Fill the holes in any order.** An app is one pipeline in one
   declaration, so its holes report together; a view helper's holes
   surface after the entry's. A helper applies one function of the
   business module per value — composing two (`rgb (mixOf channels)`)
   hides the type between them, so the module exports the composite
   (color-mixer's `mixedColor`). The seed's value is one business-named
   record (`freshCount`, `mondayMail`).

A design-system twin inverts the loop: its business module already
exists, so the view is written against known signatures. The app is
finished when no hole is left and it runs in dev mode, checked as
[building.md](building.md) describes: waiting merges are invisible to
the compiler and obvious on screen.

## What the laws guarantee

Every component and every merge obeys a small set of laws. What they
give you while writing:

- **A `do` block is again a component.** A merge of components is a
  component of the same shape, so merges nest to any depth and each can
  be read as one line.
- **Order and grouping inside a merge are not observable.** Reordering
  a merge's lines, grouping some into a `do` block of their own, or
  adding a static, a decoration or a display changes screen order and
  nothing else.
- **Faults are local.** A merge operand gets exactly its part of the
  value and never a sibling's emission, so a misbehaving line is found
  by reading that line. Lines influence each other only through a loop
  you wrote (`looped`).
- **A change arrives whole.** A change to several fields is emitted
  once, never as a half-updated row. Business functions read consistent
  state.
- **Telling asks nothing.** Feeding a button, a list or a selector the
  state does not make it emit; only the user asks. So the
  loop can feed its interactions freely, and settles instead of spinning.
- **Waiting is safe.** Putting a component that holds things back —
  `confirmed`, `focusArray`, a debounce — anywhere only delays what flows; it
  never produces a new or inconsistent value.
- **A line that shows nothing is a missing seed.** Its merge is
  waiting for a field nobody has given a value; the watchdog names it
  (below). A `stepped` line is never the cause: closed by `# stepped` it
  passes on every row it is fed.
- **What is asked carries what its interaction was told.** A transaction is
  handed that row and answers with what is known next, the whole state,
  and the last
  answer is the state: an effect that answers late overwrites what was
  edited while it ran.
- **Design systems are interchangeable.** The laws are about shapes, so
  a twin over another design system behaves the same.

They do not guarantee that your business functions are correct — that
is what the business module's unit tests are for.

## When it does not compile

Most wiring mistakes surface as `Could not match type` between two rows,
reported where the rows meet rather than where the mistake is: a row
flows down the pipeline until a line cannot take it. Read the two rows
in the message, the one the line wants and the one it got, and look
**upstream** of the reported line for the line that changed the row.

| The message | Reported at | The mistake | The fix |
| --- | --- | --- | --- |
| the state's row against `()` | the whole app expression | the loop has no seed: the entry feeds only `{}` | close the loop with `# with freshCount` (counter) |
| `Type of expression contains additional label pressed` | the transaction function, in the business module | what was asked holds a field the state does not, and the transaction function returned it | let it go: `pick asked`, or build the state from the fields (calculator's `pressKey`) |
| `Record` against `Variant`, the state's row against `Variant ()` | the whole app expression | the app is not ended: its last row still leaves it | end it with `# closed` (counter) |
| `Variant` against `Record` | `closed`, or `stepped` | an emitted case leaves unconcluded: the last line emits, or a transaction answers and nothing concludes its case | handle and conclude it on a `stepped` line, `( … ) # stepped`, or end it with a message, `( modal @l $ … ) # acknowledged` (flight-booker) |
| `( "Cout" :: … )` against `( "Count" :: … )`, the transaction's spelling first; under three or more interactions the interaction's first | the transaction in a `Semigroupoid.do` sequence; the first line of the transaction merge under one or two interactions; the first line of the interaction merge under three or more | a case spelled one way on its interaction and another on its transaction | spell the case the same on both |
| `( "Counted" :: … )` against `( "Count" :: … )` | the conclusion in a `Semigroupoid.do` sequence | the conclusion follows the interaction: the transaction is missing | add the transaction between them (`indeterminateLinearProgress # action @"Count" increment`) |
| `( "Reset" :: … )` against `( … )` | the first line of the interaction merge | no transaction takes the case | add its transaction (ticker's `… # action @"Clock ticked" tick`), or remove the interaction |
| `( "Undo" :: … )` against `( … )`; under three or more interactions `( … )` against `( "Undo" :: … )` | under one or two interactions the transaction's own line, the second's of two, or the line above it when it is the merge's last; under three or more the first line of the interaction merge | a transaction for a case the merge does not emit once: two transactions take it, or nothing emits it | keep one transaction per case; remove the transaction nothing asks, or add the interaction it was written for |
| `( "Refused" :: {}, … )` and `( … )`, in either order, `while trying to match type [ … ]` with a shorter `[ … ]` | the line below the transaction, or its own line when it is the merge's last | a transaction typed at a row other than its merge's | type every transaction of the merge at the one row of cases, named once (`save :: Tally -> Aff Done`) |
| `( "Countd" :: … )` against `( "Counted" :: … )` | the conclusion | a case spelled one way in its transactions' row and another on its conclusion | spell the case as the transactions' row does |
| `( … )` against `( "Saved" :: … )` | the conclusion | the transactions' row names a case the line's one conclusion does not take | answer with the line's one case; or end the other before the conclusion, told (`snackbar @"Saved" # acknowledged`) or with a message (`( modal @"Refused" $ … ) # acknowledged`); or conclude it on a `stepped` line of its own |
| `( "Ghost" :: … )` against `( … )` | the conclusion | a conclusion for a case the transactions' row does not name | name the conclusion's case as the row does; add the case to the row if a transaction is to answer with it |
| `Variant` against `Record`, `while matching label "Counted"` | the first of two conclusions | two conclusions on one line: the second is fed the row, not a case | a line has one conclusion: make the cases one, end one with `# acknowledged`, or give the second a `stepped` line of its own |
| `Two merge operands have the label "Count"` | a line of the merge | a label written twice on a disjoint side of its merge, where nothing beside the merge fixes its whole row: a field two operands produce (two folds of one field), two transactions of one case with no interaction above them. On a `stepped` line the interactions fix the cases, so a case two transactions take, or two interactions emit, fails as the `"Undo"` row above does | keep one operand per label; two buttons are two business actions — give each its own case and its own transaction (stopwatch's Start and Stop) |
| `( "E-mail" :: … \| t3 )` against the state's row, `while solving Cons "E-mail"` | the editor line | an editor, selector or pane names a field or case the state does not have | spell the label as the state has it, or add the field to the state |
| `( size :: Int … )` against `( … )` | the seed line | a business function names a field the state does not have | copy the signature from the hole its line reports ([Writing order](#writing-order)) |

One mistake of this kind compiles: a case of the transactions' row that no
transaction answers with. The row says what a transaction may answer,
not that one does, so the case's conclusion stands and is never reached.
When the last transaction answering with a case goes, take the case out
of the row; the compiler then points at its conclusion.

## When it does not propagate

The compiler proves the wiring, not that data reaches the screen. A
line that shows nothing or a stale readout almost always means a merge is waiting
for a field that has no value. That field belongs to an editor, a
source or the seed — never to a display — so the fix is always a seed
or a missing source. The one other cause is a line of interactions and
transactions left open: written without `# stepped` it compiles, answers
no feed, and everything below it stays blank until its first emitted
case; close it, `( … ) # stepped`. Three aids find it in the browser:

- **The starvation warning**, on by default. A merge still waiting after
  3 s prints one `console.warn` naming the missing fields and the fix,
  and logs the page elements of those fields beside it. Turn it off with
  `window.__bambikNoWarn = true`.
- **The emission trace**: `window.__bambikTrace = true` (or
  `localStorage.setItem("bambik-trace", "true")`) logs every step of
  every update as `console.debug` — enable DevTools' Verbose level. It
  prints the labels your view names.
- **The accessibility tree.** Every labelled component stamps its label
  on its element, so DevTools' accessibility view shows the app in the
  business's own words: groups as sub-records, editors as fields with
  their values, buttons as business cases.

## Looking things up

- **What a word does, its signature and options**: the module headers.
  Browse them all with `npx spago docs --open` in the app, or read the
  source under `.spago/bambik/<tag>/`: `src/PUI.purs` (the pipeline's
  words and collections), `src/PUI/Web.purs` (text, panes, the pointer,
  attributes), `src/PUI/Web/HTML.purs` (elements) and `SVG.purs` (a
  drawing's shapes), and one module per design system under
  `src/PUI/Web/` (`MDC2`, `MDC3`, `Shoelace`, `Fluent`, `Bootstrap`) —
  the same concept keeps the same name across them.
- **How it is written in a real app**: the demos under
  `.spago/bambik/<tag>/demo/`.
- **Which word fits a situation**: the [Lines](#lines) table, from
  the line you need to the word and a demo; for a design system's
  editors, interactions, statuses and typography, its module header.

## Formatting

How the code is laid out. These rules are house style — part of the
contract, but about appearance, not meaning.

- **Imports are 100% explicit, `Prelude` included.**
- **A one-line UI function is inlined.** A UI function earns its name
  only by spanning lines.
- **`$` leads, `#` trails.** What is drawn leads; the words that draw
  nothing (panes, collections, `stepped`, `looped`, `with`, `action`, …)
  trail it in a `#` chain. An element over one leaf applies it with
  `$`, never parentheses (`headline4 $ text countLine`); a chain on a
  wrapped element opens the paren before the wrapper (`( headlineSmall
  $ text wonLine ) # inCase @"won" gameOutcome`). The one exception is
  `static`, whose argument is an ocular: `static (el "input" >>> "type"
  := "checkbox")`. `#` binds tighter than `$`: where a chain must apply
  to a whole wrapped element, open the paren before the wrapper.
- **A decoration rides its element**: composed onto a container with
  `>>>` (`td >>> attrWith "style" cellFace $ …`, `span >>> clWhen
  isCompleted "todo-done" $ textAt @"title"`) or trailing a finished
  leaf with `#` (`… # tooltip "Members get 10% off"`); never leading.
- **Closing parens and `#` chains never start a line.** A trailing
  chain stays at the end of the component's last line, nested closers
  cascading onto it (`capture @"Counted" ) # stepped`). The
  exception is the app's closer, `# looped # with freshCount # closed` /
  `# with invitation # closed` / `# closed`, on its own line.
- **A long signature breaks** at 100 columns: the name on its own line,
  `::` and each `->` leading a line beneath it, a record or variant too
  long for its line one field per line under its bracket (cells).
- **Two-space indentation.** A `do` block's lines sit two columns
  deeper than its opener, `( Semigroupoid.do` included; a closer returns
  to its opener's column. No four-space steps, no alignment to a mid-line token.
