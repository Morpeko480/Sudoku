# Sudoku

A Sudoku game built with **OCaml** and **Lablgtk3**, featuring randomly generated puzzles, multiple difficulty levels, and a graphical interface.

## Features

- **Three difficulty levels:** Easy, Medium and Hard.
- **Random puzzle generation:** Every new game generates a different Sudoku puzzle.
- **Unique solutions:** Generated puzzles are checked to ensure they have exactly one solution.
- **Interactive GUI:** Enter numbers directly into the Sudoku grid.
- **Answer checking:** Check your completed board against the solution. Correct entries are highlighted in green and incorrect entries in red.

## Built With

- [OCaml](https://ocaml.org/)
- [Lablgtk3](https://github.com/garrigue/lablgtk)
- [Dune](https://dune.build/)

## Getting Started

### Prerequisites

Make sure you have OCaml, OPAM and Dune installed.

You also need the GTK3 development libraries and Lablgtk3.

### Installation

Clone the repository:

```bash
git clone https://github.com/Morpeko480/Sudoku.git
cd Sudoku
```

Install the OCaml dependencies:

```bash
opam install . --deps-only
```

Build the project:

```bash
dune build
```

### Run

```bash
dune exec gui/main.exe
```

## How to Play

1. Start the application.
2. Select a difficulty level: Easy, Medium or Hard.
3. Fill in the empty cells with numbers from 1 to 9.
4. Press **Solve** to check your answers.
5. Correct entries turn green, while incorrect entries turn red.

## Project Structure

```text
.
├── gui/
│   ├── main.ml
│   └── style.css
├── lib/
│   ├── sudoku.ml
│   └── sudoku.mli
├── dune-project
└── README.md
```


## License

This project is open source. Add a license file if you intend to distribute it.