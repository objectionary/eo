<!-- markdownlint-disable MD013 MD033 MD041 MD043 -->

<img alt="logo" src="https://www.objectionary.com/cactus.svg" height="100px" />

# eo-lowering

Folds an EO formation whose answer a compiler can already work out into a
Java atom, so that the object graph behind it is never built while the
program runs.

The whole world of a build is merged into one document for the external
`phino` binary, and every entry of it, one per formation to fold, is morphed
by a run of its own, side by side with the others. What comes back from each
run is a protocol of every operation that fired, one XML file per object in
`2-protocols`, inside the home of the lowering at `target/eo/NN-lowering`,
which becomes the body of one generated Java class per folded formation.

The pipeline is six stages. The tests are cut out of the sources, since each
of them is a program of its own and not part of the world, and every `T`
there becomes a copy of `throw`, so that its message reaches the protocol;
the entries are planted into `1-planting`, and every formation whose body
and voids are all numbers, strings, bools or bytes becomes a stub of the
table of operations, `atoms.yaml`, so that phino fires the stub instead of
folding the body of one formation into the atom of another; the world is
merged; the entries are morphed into `2-protocols`; a Java atom is rendered
into `3-atoms` for every entry whose protocol says enough, where a symbol a
stub minted becomes a dataization of the formation of the stub; and the
sources are patched with those atoms into `4-patched`, which the transpiler
reads. An entry the rendering cannot turn into Java is a taint: it keeps no
atom and stays in EO exactly as it was written.

## Calls with different receivers

When a top-level formation has only voids and a body, a call can pin down
the receiver even if the formation has no single answer across all its calls.
The planting groups complete calls by the exact objects bound to their voids,
in declaration order. It plants numbers, strings and bytes symbolically.
A closed object such as `five` keeps its own attributes, so its `plus` can
override the one on the number it decorates.

Callers are processed first. Each copy of `forward` can pass its own binding
of `y` to `foo y`. The shared body keeps the original lookup. A cycle stops
this process, and a formation needing more than eight copies gets none.
The planting records the copies and their calls in `versions.xml`. Patching
redirects a call only when the corresponding atom was rendered.

For a method that declares `^`, the receiver must resolve to the top-level
object that defines the method. The copy sits beside the original method
so both see the same receiver. For example, `42.eq 42` can call
`42.s🌵eq-1 42`. Only the explicit arguments determine which copy to use.
A call with an ambiguous receiver keeps its original lookup.

When a method has known inputs but its owner has no single input type,
a complete call can specialize the whole owner. For example, a `list`
built from a `tuple` gets its own `back` entry. The entry reads the tuple
fields through the method's parent. Calls with unknown inputs or decorators
keep the original owner. Patching uses the copy only if at least one of its
methods became an atom.
