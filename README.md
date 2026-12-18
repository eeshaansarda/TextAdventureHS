# ☀️ Text Adventure

A Haskell text adventure about the hardest part of any morning: getting out of the house.

## 🎓 About

Group project for CS2006 (Haskell 1) at the University of St Andrews. It is a team project, and the full group report is in [`Report/Report.pdf`](./Report/Report.pdf) (Markdown source: [`Report/Report.md`](./Report/Report.md)).

## 🎮 What it does

**Good morning!** Your goal is to start your day, getting out of the house and onto the street. The world has a bedroom, kitchen, bathroom, hallway, lounge and porch:

![Map of the game](./img/Map.png)

Puzzles you must solve in order:

* Find and wear your **glasses**. Until you do, all game output is "fuzzed" (some letters replaced with `▒`).
* **Brush your teeth** in the bathroom (get toothbrush and toothpaste, apply toothpaste, brush) before you can drink your coffee.
* Fetch the **key** from the lounge, then unlock and open the front door.
* Put on your **mask** before you can leave the porch.

If you get stuck, [`CHEAT.md`](./CHEAT.md) has a full walkthrough.

## 🧠 How it works

* **Parsing**: input is parsed in `Parsing.hs` and `WorldParser.hs` into dedicated `Command`, `Action`, `Direction` and `Object` data types rather than raw strings. Two commands can be given at once, joined by `and` or `then` (for example `get glasses then wear glasses`).
* **Input and output**: [Haskeline](https://hackage.haskell.org/package/haskeline) gives line editing, command history and tab completion.
* **Save and load**: `save <file>` and `load <file>` serialise the game state to JSON (via Aeson) in the `saved/` folder. A few sample saves are included there (for example `saved/woreglasses.s`).
* **Testing**: QuickCheck properties for the room and object helpers (`prop_objHere1`, `prop_RemoveObj`, `prop_move` and others) are in `Code/Adventure.hs`.

## 🏗️ Run it

Install game dependencies by running `cabal install` in the project directory, then start the game using `cabal repl`. Once GHCi loads, run `main`.

Get a list of possible commands by responding `?` to the "What now?" prompt. Other commands include `inventory`, `save <file>`, `load <file>` and `quit`.

These steps are the original instructions and match `text-adventure-hs.cabal`; they were not test-built here because no Haskell toolchain was available.

## 📁 Layout

| Path | Contents |
| ---- | -------- |
| `Code/` | Haskell source (`Adventure.hs` is the entry point; `Actions.hs`, `World.hs`, `DataDecl.hs`, `Parsing.hs`, `WorldParser.hs`) |
| `saved/` | Example saved games |
| `img/Map.png` | Map of the game world |
| `Report/` | Group report (PDF and Markdown) |
