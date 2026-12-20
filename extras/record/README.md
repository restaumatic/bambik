# extras/record — a record's known fields

**No profunctor lives here.** This package holds one function over plain
records, for the business modules of applications: a transaction is fed
the row its interaction was fed — the state, and whatever was added beside
it on the way — and answers with the state.

## What it defines

`Data.Record.Known.known :: { | p } -> { | o }` returns the fields of `o`
out of a record that has them and more. Which fields is decided by the
result type, so a transaction writes no list of them:

```purescript
type Tally = { | TallyRow () }
type Pressed = { | TallyRow ( pressed :: Key ) }

pressKey :: Pressed -> Aff [ "Key pressed" :: Tally ]
pressKey asked@{ pressed: { key } } = pure $ ."Key pressed" $ press key (known asked)
```

`Known o p` holds when every field of `o` is a field of `p` at the same
type; a field `o` names and `p` lacks is a compile error at the call.
