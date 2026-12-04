# Selections and search
Following lessons about rigidity from the MPS project, the mechanism for selection must be adaptable to selecting and pasting arbitrary sequences of syntax while validating that syntactic sorts match up with the destination. Weave already has this information in its syntax specifications of all special forms. Macros can have relaxed requirements when we don't have a specification in advance of macroexpansion. Replacement of searches should factor through the same mechanism of coherent pastes.
Being interested in semantic diffs, we also need to preserve enough provenance (where a pasted node came from) information through the copy. This is especially important for multicursor editing later.

Sometimes what appears to be an operation that requires breaking structural boundaries (e.g. deleting and inserting parentheses, or searching for a method name followed by a wildcard and its specializer) can more efficiently and accurately be done by a structured version.

## Zipper selection
[Zipper selection](https://arxiv.org/pdf/2411.16571) is a mechanism for structured editing of *one-hole contexts*. Read the paper and try it in the editor to see how it elegantly solves various editing problems without unbalancing parens. It also efficiently subsumes paredit operations like raise
```lisp
(foo a)
;; cursor on a, select context (foo _) using shift + up, cut
a
```
and convolute
```lisp
(let ((x 3))
  (baz)
  (with-bar (b)
    z))
;; cursor on z, shift + up, cut, alt-p to select let, paste around let
(with-bar (b)
  (let ((x 3))
    (baz)
    z))
```
which is why these are not implemented. Situations requiring forward slurp/barf can usually be done by cutting first, but for the common case I'll make left-paren `(` wrapping work with selections by pasting the contents into a functional hole.

As mentioned in the README, selection implements a sequence-structured extension that Henry Blanchette suggested to me at ICFP 2026. The idea is that if our ast datatype is s-expression like, instead of a hole containing a single AST it can represent a *sequence* of nodes. This allows edits like the following.

```lisp
a
(progn
 b
 c)
// select b and c, then after cutting and pasting progn
(progn
 a
 b)
c
```
For coherent pasting, we need to verify the paste target has sorts compatible with the zipper's hole when it was cut (TODO). Cutting also requires the sort of the zipper's root to be compatible with the nodes in the sequence which will be cut into its place.

## Search
The second most common selection operation besides an ordinary cursor selection is search.
We can imagine a few kinds, depending on whether to search structurally or textually.
We need textual search for a particular string representation within all nodes including docstrings and comments (not crossing a node boundary). But also:

### Expression search
Searching for a particular binding context, especially multiline is unscalable and usually inaccurate with regexes, since the problem of bracket counting is context-free:
```lisp
(let ((...(list ...))
      ...
      (list (foo)))
```
What we want is to type an actual expression like `(let ((x (foo))) _)` or `defmethod foo :around (_) _` or `loop finally` and have our query match against code in the same context. `&rest/body` and macros support fuzzy subsequence matching by default, positional syntax matches against prefixes with holes matching anything and `&optional` parts of syntax can be omitted in the query. Typed symbols and literals indicate an exact textual match (subject to change).

```
;; in general, by 'fuzzy subsequence' I mean the query
(a0 a1 a2...)
;; matches
(... a0 ... a1 ... a2 ...)

(let ((x)) _)
;; matches
(let ((x (comp))) ...)

(defmethod _ :around () _)
;; matches
(defmethod foo :around ((foo t)) ...)

(defun foo (param) _)
;; matches
(defun foo (bar baz param) "docstring" _)

;; optional
(if a b)
;; matches
(if a b c)
```

Search only works over a specified syntactic context. For example, should a typed call `(list _)` match against the binding representation of a `let` and a call to list even though you're probably looking only for the latter? A text search would match all these, but weave should distinguish those contexts as you intend.

Sometimes we wish to also search quoted contexts, e.g. in macro definitions (TODO implement this in frontend), this is done cleanly by unparsing the ast node and using existing matching for quoted data.
``` lisp
(with-foo (_) _)
;; matches quoted code
`...(with-foo (,@bindings) ,@body)
```

## refactor and implementation plan
1. Decouple binders from node classes, these should be sorts determined by an owning node
   * ~~remove usages of change-class~~
   * ~~macro-calls store a set of binders~~
2. Introduce `map-node node f(child,spec,id)` for mapping over locations.
   * ~~manual cases~~
   * ~~generated bindings~~
3. Implement sequence search in different contexts sharing the recursive traversal and fuzzy matching logic
   * ~~generic traversal~~
   * ~~node-matching~~
   * ~~unevaluated matching~~
   * ~~frontend~~ C-s
4. Introduce update records for provenance tracking later, add a parameter `keep-identity` that works for single substitutions
   * for slots (replace :id id :node newnode)
   * for list positions (splice :id id :index i insert :insert (list nodes) :delete int)
   * change signature to `update node update-records`
5. Implement replacement planning: from input selection specs <-> update records, and replacement target spec, compute update records for the replacement. This must return both a final new node and a translated focus (last replacement?) for code sharing with search/replace.
