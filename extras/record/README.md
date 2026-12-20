# extras/record — a record's known fields

**No profunctor lives here.** This package holds one function over plain
records: the fields of a narrower row out of a record that has them and
more.

## What it defines

`Data.Record.Known.known :: { | p } -> { | o }` returns the fields of `o`
out of a record that has them and more. Which fields is decided by the
result type, so a call writes no list of them:

```purescript
narrowed :: { a :: Int, b :: String, c :: Boolean } -> { a :: Int, c :: Boolean }
narrowed = known
```

`Known o p` holds when every field of `o` is a field of `p` at the same
type; a field `o` names and `p` lacks is a compile error at the call.
