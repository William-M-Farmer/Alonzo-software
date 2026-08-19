# Alonzo Type and Expression Editor

Alonzo Editor is a local browser application for constructing, type-checking,
comparing, and unfolding expressions in Alonzo compact notation. It is a
structural editor: users choose constructors and edit their fields instead of
typing notation by hand.

## Run the editor

Install [GHCup](https://www.haskell.org/ghcup/) and use the tested toolchain:

```sh
ghcup install ghc 9.6.6
ghcup set ghc 9.6.6
ghcup install cabal 3.12.1.0
ghcup set cabal 3.12.1.0
```

From this directory, run:

```sh
cabal update
cabal run alonzo
```

Keep the terminal open and visit <http://localhost:3000>. To use another port,
set `ALONZO_PORT`, for example:

```sh
ALONZO_PORT=3001 cabal run alonzo
```

The first run downloads and builds the Haskell dependencies. Internet access
is also needed for MathJax rendering from jsDelivr.

## Learn the editor

The [user guide](documentation/editor-documentation.pdf) covers setup, the
editing interface, type checking, aliases, unfolding, comparison, project
import/export, keyboard shortcuts, and troubleshooting.

Browser autosave is convenient but local to the exact browser profile and
address. Use **Export project** to create durable `.alonzo` backups.

## Frontend development

The compiled frontend is committed so running the editor does not require
Node.js. When changing files in `editor/src`, rebuild them with:

```sh
cd editor
npm ci
npm run build
```

Then run the application from this repository directory with `cabal run
alonzo`.

## Project layout

- `Main.hs` and the top-level Haskell modules provide the local server,
  conversion APIs, type checking, comparison, and unfolding.
- `CompactNotation`, `CompactToLatex`, and `CompactUnfold` contain the core
  editor logic.
- `editor/src` contains the TypeScript frontend; `editor/public` contains the
  browser-ready application.
- `documentation` contains the user guide and its LaTeX source.

The repository-level `LICENSE` applies to this project.
