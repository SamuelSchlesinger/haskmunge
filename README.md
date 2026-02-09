# haskmunge

An interactive terminal UI for refactoring Haskell module structures.

Haskell projects tend to accumulate module debt: declarations end up in the
wrong module, modules grow too large or too small, and reorganizing by hand
means tediously updating imports, exports, and qualified references across the
entire project. haskmunge makes this painless by letting you point at
declarations and move them where they belong, with the tool handling all the
bookkeeping.

## What it does

haskmunge parses your project with GHC's own parser, presents it in a
two-pane TUI (modules on the left, declarations on the right), and supports
these operations:

- **Move declaration** (`m`) -- move a function, type, class, or instance to
  another module. haskmunge traces dependencies through the AST, asks how you
  want to resolve each one (move together, add import, or skip), detects
  circular dependencies before applying, and updates every import/export
  across the project.

- **Split module** (`Space` to select, then `s`) -- extract a subset of
  declarations into a new module. Imports are carried over, and remaining code
  that depends on the split declarations gets new imports automatically.

- **Merge modules** (`M`) -- fold one module entirely into another, rewriting
  all imports project-wide.

- **Rename module** (`r`) -- rename a module and its file, updating every
  import and the `.cabal` file.

- **Create module** (`n`) -- scaffold a new empty module and register it in
  `.cabal`.

- **Reorder declarations** (`J`/`K`) -- move a declaration up or down within
  its module.

Every destructive operation shows a color-coded diff preview before applying.
You can scroll through the diff with `j`/`k`, press Enter to apply, or Esc to
cancel.

## Building

Requires GHC 9.6.7 and cabal-install:

```
cabal build
```

## Usage

```
haskmunge PROJECT_DIR
```

Point it at the source directory of a Haskell project:

```
haskmunge src/
```

### Keybindings

| Key | Action |
|-----|--------|
| `Tab` | Switch between module and declaration panes |
| `j` / `k` | Navigate up/down |
| `Enter` | Select / confirm |
| `m` | Move declaration to another module |
| `M` | Merge current module into another |
| `n` | Create new module |
| `r` | Rename current module |
| `Space` | Toggle declaration selection (for split) |
| `s` | Split selected declarations into new module |
| `J` / `K` | Reorder declaration down/up |
| `c` | Run compilation check |
| `f` | Format current module |
| `F` | Toggle formatter on/off |
| `?` | Help |
| `Esc` / `q` | Quit (or close dialog) |

## Design

haskmunge uses GHC's parser directly, so it understands the full Haskell
syntax. Dependency analysis walks the AST with SYB generics to find every name
a declaration references, resolving qualified names through import metadata.

The refactoring engine produces an `EditPlan` (a set of source edits keyed by
file path, plus file renames and new module registrations). Edits are applied
bottom-to-top so line numbers stay valid. After applying, the project is
re-parsed from disk to rebuild state.

Cycle detection uses strongly connected components on the module import graph.
When a move would introduce a new cycle, haskmunge warns you and lets you
decide whether to proceed.

Formatter integration (ormolu, fourmolu, or stylish-haskell) is auto-detected
from config files and PATH. When enabled, modified files are formatted
automatically after each refactoring operation.

## Author

Samuel Schlesinger (<sgschlesinger@gmail.com>)
