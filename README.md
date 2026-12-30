# Functional RPG Combat Simulator

Fight a Goblin in a turn-based terminal game written in Haskell for a functional
programming course. Each round takes a player action and the current battle
state and returns either an error or a new state.

## Build and run

Use GHC and GNU Make in a Unix-like shell. The Haskell code uses only the
`base` library bundled with GHC. From the project root, run

```sh
make build
make run
```

You can also start the compiled game directly with `./build/app/rpg`.
Use `make repl` to explore the modules in GHCi. Use `make clean` to remove
the entire `build/` directory.

## How to play

Enter a nonblank name, then choose `warrior`, `mage` or `rogue`. Everyone
starts at full health. The Warrior has the most HP, the Rogue hits hardest
with physical attacks, and only the Mage can cast a spell.

| Character | HP | Attack | Defense | Mana | Potions |
| --- | ---: | ---: | ---: | ---: | ---: |
| Warrior | 30 | 8 | 3 | 0 | 2 |
| Mage | 22 | 6 | 1 | 12 | 2 |
| Rogue | 24 | 9 | 2 | 0 | 2 |
| Goblin | 30 | 7 | 2 | 0 | 1 |

You act first each round. Enter one full command per line. Class names and
commands ignore case and extra whitespace.

| Command | Effect |
| --- | --- |
| `attack` | Deal attack power minus the target's defense, with a minimum of 1 damage. |
| `defend` | Halve the next hit, rounding down to a minimum of 1. Repeated defense does not stack. |
| `cast spell` | Spend 4 mana to deal 10 damage. The spell bypasses ordinary defense, but active defense still applies. |
| `drink potion` | Use one potion to restore up to 10 HP. You must be below full health. |

If the Goblin survives, it drinks its potion at 10 HP or less when available.
Otherwise it attacks. The game prints the round's events and updated stats.
You win when the Goblin reaches 0 HP and lose when your HP reaches 0.
Invalid commands and rejected actions cost no turn. End input (Ctrl+D on an
empty line in a Unix terminal) to exit early.

## Tests

The terminal suite uses Bash with coprocess support, GNU `timeout` and
`diff`. Run both suites from the project root.

```sh
make build
make test
bash tests/terminal.sh build/app/rpg
```

The Haskell suite checks the rules, parsing and complete round sequences.
The Bash suite checks game transcripts, retries, prompt timing and end of
input. To check the test runner itself, run
`build/tests/tests --self-test-failure` after `make test`. This separate
diagnostic deliberately prints a failure and exits with status 1.

## Project structure

| Path | Purpose |
| --- | --- |
| `app/Main.hs` | Starts the game. |
| `src/Types.hs` | Defines algebraic data types, character records and the initial battle. |
| `src/Combat.hs` | Resolves actions, rounds and outcomes with pure functions and immutable record updates. |
| `src/EnemyAI.hs` | Chooses the Goblin's next action from its current stats. |
| `src/Game.hs` | Parses commands and runs the recursive terminal loop. |
| `tests/Test.hs` | Runs the Haskell checks. |
| `tests/terminal.sh` | Tests the compiled game through standard input and output. |
| `Makefile` | Builds the game and tests in separate directories under `build/`. |

The game uses pattern matching on `Maybe` for parsing and outcomes, and
`Either` for action errors and successful state changes. Terminal input and
output stay in `IO`, so tests can call the combat rules directly.

## Limitations

Each run contains one deterministic encounter with the same opponent.
The Mage has one spell and cannot recover mana. There is no save system
or progression between games.
