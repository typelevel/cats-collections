# HashMap

`HashMap[K, V]` is an immutable collection that associates each key of type
`K` with one value of type `V`. It uses a Cats `Hash[K]` instance to compute
hash codes and compare keys for equality. The values need no `Hash` instance.

Like [HashSet](hashset.md), it uses a Compressed Hash-Array Mapped Prefix-tree
(CHAMP). An update copies the path to the changed entry and shares unchanged
branches with the original map.

## Looking up and updating values

Suppose you're tracking how many copies of each book are available.
`get` returns an `Option`, while `getOrElse` lets you supply a default
for a missing title.

```scala mdoc
import cats.collections.HashMap
import cats.implicits._

val stock = HashMap("Dune" -> 2, "Emma" -> 1)
stock.get("Dune")
stock.get("Dracula")
stock.getOrElse("Dracula", 0)
```

Use `updated` to replace a count or add a new title. Use `removed` to
drop a title entirely. The original inventory stays available.

```scala mdoc
val revised = stock.updated("Dune", 3).updated("Dracula", 1).removed("Emma")
revised.get("Dune")
revised.contains("Emma")
stock.get("Dune")
```

## Choosing how keys compare

A custom `Hash` lets you decide when two keys refer to the same entry.
For example, two editions with the same ISBN should match even if their
titles are formatted differently. `Hash.by` uses the ISBN for both hashing
and equality.

```scala mdoc:silent
import cats.kernel.Hash

case class Edition(isbn: String, title: String)
implicit val editionHash: Hash[Edition] = Hash.by[Edition, String](_.isbn)
```

```scala mdoc
val copies = HashMap(Edition("9780441172719", "Dune") -> 2)
copies.get(Edition("9780441172719", "DUNE"))
```
