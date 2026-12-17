# move-it

Move the current line or region up, down, left, or right with a single
keystroke. Vertical moves carry text between lines. Horizontal moves re-indent a
line or a region spanning several, and shift a region within its line by
characters, stopping at either end. The region stays selected, so you can keep
going.

move-it is inspired by [move-text](https://github.com/emacsfodder/move-text) and
[drag-stuff](https://github.com/rejeep/drag-stuff.el) and covers much of the
same ground. Where it puts its attention is multi-line regions — whether they
travel up and down as whole lines or as a plain run of characters, and whether
a region finds its way back to its original column after crossing lines too
short to hold it. Both are options, described under
[Customization](#customization).

Requires Emacs 27.1 or later. No other dependencies.

## Installation

With `use-package` on Emacs 30 or later:

```elisp
(use-package move-it
  :vc (:url "https://github.com/mmctl/move-it" :branch "main" :rev :newest)
  :bind (("M-<up>"    . move-it-up)
         ("M-<down>"  . move-it-down)
         ("M-<left>"  . move-it-left)
         ("M-<right>" . move-it-right)))
```

On Emacs 29, install it first and bind the keys yourself:

```elisp
(package-vc-install "https://github.com/mmctl/move-it")
```

Or clone the repository, put it on your `load-path`, and `(require 'move-it)`.

## Usage

The four commands you bind above do the obvious thing. With no region, they act
on the line at point:

```
one                                one
two      ── M-<down> ──▶           three
three                              two
```

Left and right change the line's indentation:

```
def f():                           def f():
return 1 ── C-u 4 M-<right> ──▶        return 1
```

A prefix argument says how far to go, and a negative one flips the direction:
`C-u 3 M-<down>` moves three lines down, `C-u -3 M-<down>` moves three lines up.

Lines hidden by folding still count as lines: moving a line down past a folded
outline heading puts it inside the fold, where it is hidden too.

### With a region

In the examples below the selected region is shown in `⟦brackets⟧`.

A region on a **single line** moves just those characters, keeping the column
when it can. Note that the text is inserted at the destination, not swapped with
what is already there:

```
aaaa aaaa                          aaaa aaaa
bbbb ⟦WORD⟧ ── M-<down> ──▶        bbbb
cccc cccc                          cccc WORDcccc
```

A region spanning **several lines** moves those lines as a block, and indents
them as a block:

```
L1                                 L1
⟦L2                                L4
L3⟧      ── M-<down> ──▶           L2
L4                                 L3
```

The region stays selected afterwards, so you can keep moving it. Set
`move-it-multi-line-region-whole-lines` to `nil` if you would rather a
multi-line region move up and down like the single-line case.

## Commands

Every command takes a prefix argument. The `line` and `region` variants are
useful when you want one behaviour unconditionally.

| Commands | Act on |
| --- | --- |
| `move-it-up` `move-it-down` `move-it-left` `move-it-right` | the region if one is active, otherwise the line at point |
| `move-it-line-up` `move-it-line-down` `move-it-line-left` `move-it-line-right` | always the line at point |
| `move-it-region-up` `move-it-region-down` `move-it-region-left` `move-it-region-right` | always the region |

## Customization

`M-x customize-group RET move-it RET`, or set them directly:

**`move-it-multi-line-region-whole-lines`** (default `t`) — move a region
spanning more than one line up and down as a block of whole lines. With `nil`,
it moves up and down as a plain run of characters, exactly like a single-line
one. Left and right indent a multi-line region as a block either way.

**`move-it-maintain-region-start-column`** (default `t`) — remember the column a
region started in for as long as you keep moving it vertically, so it returns to
that column after passing lines too short to hold it. With `nil`, each move uses
whatever column the region currently sits in.

## Development

`make` byte-compiles with warnings as errors, runs `checkdoc`, and runs the ERT
suite in `test/`. Individual targets are `compile`, `checkdoc`, and `test`.
Nothing beyond Emacs itself is needed.

```console
$ make
```

## License

GPL-3.0-or-later. See [LICENSE](LICENSE).
