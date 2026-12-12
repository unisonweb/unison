# Testing functions that use the base library

``` ucm
> lib.install @unison/base/releases/3.35.0

  I installed @unison/base/releases/3.35.0 into
  lib.unison_base_3_35_0
```

This just verifies that a `Map` prints out nicely, as a call to `Map.fromList`:

``` unison
> Map.fromList [("Alice", 1), ("Bob", 2), ("Carol", 3)]

> Map.fromList (List.range 0 25 |> List.map (i -> (i,i)))
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  No changes found.

    1 | > Map.fromList [("Alice", 1), ("Bob", 2), ("Carol", 3)]
          ⧩
          internal.Bin
            3
            "Bob"
            2
            (internal.Bin 1 "Alice" 1 internal.Tip internal.Tip)
            (internal.Bin 1 "Carol" 3 internal.Tip internal.Tip)

    3 | > Map.fromList (List.range 0 25 |> List.map (i -> (i,i)))
          ⧩
          internal.Bin
            25
            15
            15
            (internal.Bin
              15
              7
              7
              (internal.Bin
                7
                3
                3
                (internal.Bin
                  3
                  1
                  1
                  (internal.Bin 1 0 0 internal.Tip internal.Tip)
                  (internal.Bin 1 2 2 internal.Tip internal.Tip))
                (internal.Bin
                  3
                  5
                  5
                  (internal.Bin 1 4 4 internal.Tip internal.Tip)
                  (internal.Bin 1 6 6 internal.Tip internal.Tip)))
              (internal.Bin
                7
                11
                11
                (internal.Bin
                  3
                  9
                  9
                  (internal.Bin 1 8 8 internal.Tip internal.Tip)
                  (internal.Bin
                    1 10 10 internal.Tip internal.Tip))
                (internal.Bin
                  3
                  13
                  13
                  (internal.Bin
                    1 12 12 internal.Tip internal.Tip)
                  (internal.Bin
                    1 14 14 internal.Tip internal.Tip))))
            (internal.Bin
              9
              19
              19
              (internal.Bin
                3
                17
                17
                (internal.Bin 1 16 16 internal.Tip internal.Tip)
                (internal.Bin 1 18 18 internal.Tip internal.Tip))
              (internal.Bin
                5
                23
                23
                (internal.Bin
                  3
                  21
                  21
                  (internal.Bin
                    1 20 20 internal.Tip internal.Tip)
                  (internal.Bin
                    1 22 22 internal.Tip internal.Tip))
                (internal.Bin 1 24 24 internal.Tip internal.Tip)))
```
