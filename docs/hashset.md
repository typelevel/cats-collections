# HashSet

`HashSet[A]` is an immutable collection of distinct elements. A Cats
`Hash[A]` instance defines how to hash elements and when two elements
count as equal. Use [HashMap](hashmap.md) if you also need a value
associated with each element.

Both collections use a Compressed Hash-Array Mapped Prefix-tree (CHAMP).
Adding or removing an element lets the new set share unchanged branches
with the original set.

## Checking membership

A reading list only needs one entry per title. Adding a title that's
already present leaves the size unchanged.

```scala mdoc
import cats.collections.HashSet
import cats.implicits._

val readingList = HashSet("Dune", "Emma")
readingList.add("Dune").size
val remaining = readingList.add("Dracula").remove("Emma")
remaining.contains("Emma")
readingList.contains("Emma")
```

## Combining sets

Given two reading lists, use `union` for all titles, `intersect` for
titles on both lists, and `diff` for titles on the first list only.
Sets have no guaranteed iteration order, so these examples sort the
titles for display.

```scala mdoc
val bookClub = HashSet("Emma", "Dracula")
readingList.union(bookClub).iterator.toList.sorted
readingList.intersect(bookClub).iterator.toList.sorted
readingList.diff(bookClub).iterator.toList.sorted
```
