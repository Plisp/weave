# Weave WIP - a fluid structural editor

The goal of this project is to raise the bar for interactive lisp development using an informative semantic model of code.
Structural editing has known ergonomic benefits even in text editors (e.g. emacs paredit, vim), adapted here to a fully tree-structured context. A promising application is provenance-aware tooling - utilizing a richer command calculus to avoid the ambiguities of intent inherent in text-based editing and static analysis, enabling automated refactoring and incremental deterministic analyses.

* `ast.lisp` is an almost complete parser for CL.
* `tui.lisp` is a terminal UI using [uncursed](https://github.com/plisp/uncursed)
* `commands.lisp` implements most editing commands
* `entry-point.lisp` invokes the tui, check `build.sh`
* `indentation.lisp` contains formatting rules for both frontend and serializer
* `serialization.lisp` controls writing formatted source to disk and checking syntactic equivalence
* `indent.sh DIR` autoformats a source directory using the checked serializer. Currently weave's source is fully autoindented by itself

Some points of interest:

* An interesting technique is used to lexically analyse macro calls without manual specification, I'm working on a writeup for ELS next year.
* Currently implemented is a generalization of zipper selection as described in [pantograph](https://arxiv.org/pdf/2411.16571), a big inspiration for this project. See `Selection.md`.
* AST-level search is supported for accurate contextual matching, see `Selection.md`.
* Recursive stack debugging will be supported without threads, similar to emacs recursive editing (stream-accepting restarts and commuting successful resumed commands are not yet done).

Ask me on the lisp discord if you have any questions :D

## Running
Currently only testing on sbcl due to non-standard macroexpansions, sbcl-specific interfaces and performance. Run `build.sh` to dump an executable that takes a file argument. Warning: this will load systems and perform macroexpansion, so run only on trusted code.

### Interactive development
In a terminal load
```lisp
(ql:quickload :slynk) ; for slime users this is swank
(slynk:create-server :dont-close t :port 4005)
(loop (sleep 1))
```

In emacs, sly-connect to 4005 and
```lisp
(ql:quickload :weave)
(weave-tui:main)
```

### Keybindings:
* `Space` inserts or moves to the next hole
* `(` wraps contextually
* `Tab/Backtab` scroll completions
* `Enter` expands the symbol/completion at point into a call
* `Ctrl-n/p/b/f` (and arrow keys) move by atom and goal column
* `Ctrl-s` fuzzy expression search: see `Selection.md`
* `Alt-n/p` move by parent stack
* `Alt-P` move by parent until reaching a non-evaluated position
* `Alt-op` for op in `+,-,*,/` wraps the current node in arithmetic

* `Shift-left/right` starts a selection
* `Shift-up/down` adjusts a zipper selection
* `Ctrl-x/c/v` cut, copy and paste

* `Ctrl-w` close buffer
* `Alt-o` switch buffer
* `Alt-e` evaluation
* `Ctrl-Alt-s` save formatted source to disk, checked for ast equivalence so fairly safe but will change formatting

## LLM disclosure
LLM assistance has been used to investigate edge cases and generate corresponding regression tests. These checks were helpful as I'd never attempted a project of this scale. It produced a useful shim surveying correctness of the early parser and usage patterns of certain ill-behaved (reader) macros across locally downloaded repositories and weave's own source, and the `indent.sh` script. I also experimented with generation including mechanical but error-prone translation tasks, particularly standard parsing of reader syntax using eclector, porting SLIME's indentation rules and prototyping some drawing code (almost every line being read or rewritten as I altered underspecified behavior).

However most of weave's source (in `src`) is quite semantically dense and encapsulates many cross-cutting design decisions requiring creative thought. Going forward, I've opted to handwrite changes to `src/` to ensure code quality and better understand the tooling deficiencies that induce a need for LLMs.
