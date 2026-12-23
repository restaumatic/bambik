# PUI.Chat: a chat harness where the application keeps the script

Most LLM harnesses hand the LLM a list of tools and let it decide what happens next. `PUI.Chat` does the opposite. The application is an ordinary typed program that knows, at every moment, what it can say and what can be done. The LLM reads that as a document and picks among the moves on offer. It supplies the language; the application supplies the behaviour.

It fits conversations with a known shape: booking a table, taking an order, working a support ticket. It is experimental, like the rest of Bambik.

## What an application looks like

A thermostat that can be turned up or down, complete:

```purescript
thermostat :: Effect Unit
thermostat =
  claudeChat $ Semigroupoid.do
    says heatingLine
    ( Semigroupoid.do
      AnyOf.do
        offers @"Warmer"
        offers @"Cooler"
      OneOf.do
        working # action @"Warmer" turnUp
        working # action @"Cooler" turnDown
      capture @"Heating changed" ) # stepped
  # looped # with mildEvening # closed
```

`heatingLine`, `turnUp`, `turnDown` and `mildEvening` are plain functions and values of a business module that names no chat, no LLM and no prompt. The script reads top to bottom as what the chat says, what it offers, what each offer does and what comes of it.

A person then talks to it in their own words ("it's a bit cold in here"), and the LLM makes the move `Warmer`.

## How a turn works

1. The application holds a **document**: the lines it says and the moves it offers, each move under a ref such as `[e1] offers "Warmer"`.
2. A request to the LLM carries three things: the application's **outline** (everything it can ever say or offer), the **conversation** so far, and the **current document**.
3. The LLM answers with words for the person, with moves, or with both. It has one tool, `perform {ref, value}`.
4. A move changes the state, and the application writes a new document that replaces the old one. The loop continues until the LLM only speaks.

## Selling points

- **The application stays in charge.** A move that is not in the document cannot be made: the session refuses it and nothing happens. Confirmations, validations and steps with no way back are structure in the program, not sentences in a prompt that the LLM may or may not follow.
- **No stale context.** Each document is complete and current. The LLM is never shown an earlier document, call or result, so it cannot act on something that is no longer true.
- **No prompt engineering per application.** The outline is read off the program as built. From it the LLM can already answer "what is this for?", "what can I do here?" and "can you do X?" before anything has happened.
- **Small, cache-friendly requests.** The tool list never changes, the outline never changes, and the conversation only grows, so all of it is served from the prompt cache. Only the document is new in each request.
- **A small LLM is enough.** Choosing among offered moves is an easy task. The demos run on Claude Haiku 5.5, several moves per answer.
- **Testable without an LLM.** The session's laws and the turn loop are checked in the ordinary test suite against scripted replies. No recorded transcripts, no evals needed to know the loop is right.
- **LLM-agnostic.** `PUI.Chat` names no LLM and has no transport. A port supplies one function that asks and one that says; `PUI.Chat.Claude` is the port to Claude.
- **One business module, two platforms.** The same business module can sit under a chat script and under a web page built with `PUI.Web`.

## Where it stands among other harnesses

| | PUI.Chat | Tool-calling agent loops | Browser and computer-use agents | Dialog managers |
|---|---|---|---|---|
| Examples | | Messages API tool loop, Claude Agent SDK, LangGraph, OpenAI Agents SDK | Playwright MCP, computer use | Rasa flows, Dialogflow CX |
| Who decides what can happen next | The application | The LLM | The page | The flow |
| What the LLM acts on | Refs in a document the application wrote for it | A fixed list of functions | Refs in a snapshot of a page made for people | Intents and slots |
| Context | Outline, conversation, current document | Growing transcript of calls and results | Growing transcript with snapshots | Slots and flow position |
| The flow is written as | A typed program | Prompt and tool descriptions | Whatever the site does | Flow configuration |
| Open-ended tasks | No | Yes | Yes | No |

- **Against tool-calling agent loops**, `PUI.Chat` trades freedom for certainty. An agent loop can combine tools in ways nobody planned, which is what research and coding need. It also means every rule ("confirm before charging the card") is a request to the LLM. Here the rule is the program.
- **Against browser agents**, the loop is the same (read a document, act on a ref) but there is no page in between. The application writes directly for the LLM, so there is nothing to scrape and no element it did not intend to offer.
- **Against dialog managers**, the division of labour is the same (the application owns the flow, the LLM owns the language) but the flow is a program with types, functions and tests, not a configuration format.
- **Generative UI** (AG-UI, MCP elicitation) is the mirror image: there an LLM produces an interface for a person, here an application produces one for an LLM.

## What it does not do

- It is not an agent framework. The LLM cannot do what the application did not script.
- The LLM does not carry its own reasoning from one step to the next; it sees only what the document and the conversation show.
- A move's `value` is checked by the application at run time, not by a schema per function.
- There is no streaming, compaction, persistence or tracing yet, and requests grow with the conversation.
- The one driver so far runs in a terminal.

## Try it

```
npx spago build
ant auth login   # or set ANTHROPIC_API_KEY, ant CLI: https://platform.claude.com/docs/en/cli-sdks-libraries/cli/quickstart
npm run chat -- thermostat
npm run chat -- ticket-desk --show   # each API request and response, tokens and price
```

The applications are in `demo/chat/`: thermostat, table-booking, pizza-order and the larger ticket-desk. The header of `src/PUI/Chat.purs` states the vocabulary, the session's laws and the turn.
