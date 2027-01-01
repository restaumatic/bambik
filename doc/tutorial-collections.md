# Collections

A collection shows one item per row of an array. You write the line of one
item; the collection repeats it. This chapter assumes you have written a
small app already: lines, a `stepped` line, `looped`.

## Rows need a key

Every item is a record, and one of its fields tells it apart from the
others. You name that field wherever you write a collection:

```purescript
type Todo = { "Done" :: Boolean, id :: Int, title :: String }
```

The key is what lets an item stay itself. When the array changes, an item
whose key is still there is updated where it stands and keeps its focus; a
reordered array moves the items. Nothing is rebuilt.

## A list that is only shown

Where your vocabulary has a list element, the list is the collection. It
takes the key, a read function that gives the rows, and the line of one
item:

```purescript
ul @"number" lapRows $ li $ text lapLine
```

Both functions live in the business module. One is typed at the row the
line is fed, the other at the item:

```purescript
lapRows :: Stopwatch -> Array Lap
lapLine :: Lap -> String
```

Inside the list you are at the item's row, so `text lapLine` and
`textAt @"title"` read the item, not the app's state.

A list you would write by hand, three fixed notes, is the same line: the
business module names the rows, `list @"note" darkroomNotes $ listItem $
textAt @"note"`.

## A list that is edited

When the items hold editors, the list must know where to write an edit
back. Use the `…At` form and name the field that stores the array instead
of a read function:

```purescript
listAt @"zone" @"zones" $
  listItem $ Semigroupoid.do
    labelLarge $ text zoneLine
    sliderLive' @"Fee" { unit: "€" }
```

Moving one slider updates that item in `zones`, and the line emits the
row with the new array in it. An item cannot change its own key.

Often you show only some of the stored rows: the active todos, the rows
sorted. `listWithin` takes the stored field and a function that selects
from it:

```purescript
listWithin @"id" @"todos" visibleEntries $
  listItem $ Semigroupoid.do
    iconToggle @"Done" { onIcon: "check_circle", offIcon: "radio_button_unchecked" }
    textAt @"title"
```

`visibleEntries :: Todos -> Array Todo` chooses and orders stored rows.
Edits go back to `todos` by key, so ticking a todo under the *Active*
filter changes the stored todo.

## An item that asks for something

A button in an item emits a case, and the transaction that answers it must
know which item it was. The collection takes one more label for that: the
field the item goes under.

```purescript
( dataRow $ AnyOf.do
  …
  dataCell $ iconButton @"Unit removed" "remove" ) # atArrayOf @"product" @"line" cartLines
```

The case carries the row the collection was fed, with the item beside it
at `line`. The action reads it and looks nothing up:

```purescript
removeUnit :: { | CartRow ( line :: CartLine ) } -> Aff [ "Cart changed" :: Cart ]
removeUnit { line: { product: name }, order, products } = …
```

Adding, removing and reordering are always done this way: by an action
over the state, on the app's `stepped` line. The collection then shows
the new array.

## Outside a list element

The list words exist only for elements that are a list and nothing else:
`ul`, `ol`, `dl`, `tbody` in plain HTML, `list` and `imageList` in
Material, `listGroup` in Bootstrap. Under any other element, a `div`, a
table row, a frame of your own, write the item's line and trail it with
the matching word from `PUI`:

| You have | List word | Under any other element |
| --- | --- | --- |
| rows to show, from a read function | `list @k rows $ …` | `( … ) # focusArrayOf @k rows` |
| a stored array, edited | `listAt @k @field $ …` | `( … ) # focusArrayField @k @field` |
| a selection of a stored array, edited | `listWithin @k @field select $ …` | `( … ) # focusArrayWithin @k @field select` |
| items that emit cases | `pickList @case @k @item rows $ …`, whose rows are the buttons | `( … ) # atArrayOf @k @item rows` |

The two columns mean the same. The list word leads because the list shows
something; the trailing word shows nothing, so it follows the line it
repeats.

## Where to look next

- **todo-list**, **stopwatch**, **shopping-cart**, **venue**: the lines
  above, in full.
- **potluck**: every guest picks one dish, and the array comes back once
  all have chosen.
- **folder-tree**: a collection whose items contain the same collection.
- `writing.md`, *Collections*: the rules this chapter leaves out.
