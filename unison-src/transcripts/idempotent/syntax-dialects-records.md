# Editing records in other dialects

``` ucm :hide
scratch/main> builtins.mergeio
```

``` unison :hide
pick r = match r with
  { y: second, x: first } -> first Nat.+ (second Nat.* 10)

point = { x: 3, y: 4 }

inc n = n Nat.+ 1
twice n = inc (inc n)
```

``` ucm :hide
scratch/main> add

scratch/main> syntax.set sexpr
```

The field names and their binders must stay paired when sorted.

``` ucm
scratch/main> edit.to sexpr.u pick point

  ☝️

  I added 2 definitions to the top of sexpr.u

  You can edit them there, then run `update` to replace the
  definitions currently in this namespace.

scratch/main> load sexpr.u

  Loading changes detected in sexpr.u.

  No changes found.
```

``` unison :added-by-ucm sexpr.u
(: pick (-> @{x: Nat, y: Nat} Nat))
(defn pick (r)
  (match r (case @{x: first, y: second} (Nat.+ first (Nat.* second 10)))))

(: point @{x: Nat, y: Nat})
(def point @{x: 3, y: 4})
```

``` unison :hide

```

``` ucm
scratch/main> syntax.set curlison

scratch/main> edit.to curlison.u pick point

  ☝️

  I added 2 definitions to the top of curlison.u

  You can edit them there, then run `update` to replace the
  definitions currently in this namespace.

scratch/main> load curlison.u

  Loading changes detected in curlison.u.

  No changes found.
```

``` unison :added-by-ucm curlison.u
Nat pick(@{x: Nat, y: Nat} r) {
  return match (r) {
    @{x: first, y: second} => first Nat.+ second Nat.* 10;
  };
}

@{x: Nat, y: Nat} point = @{x: 3, y: 4};
```

``` unison :hide

```

``` ucm
scratch/main> syntax.set pyson

scratch/main> edit.to pyson.u pick point

  ☝️

  I added 2 definitions to the top of pyson.u

  You can edit them there, then run `update` to replace the
  definitions currently in this namespace.

scratch/main> load pyson.u

  Loading changes detected in pyson.u.

  No changes found.

scratch/main> syntax.set sexpr
```

``` unison :added-by-ucm pyson.u
pick : @{x: Nat, y: Nat} -> Nat
def pick(r):
  match r:
    case @{x: first, y: second}:
      first Nat.+ second Nat.* 10

point : @{x: Nat, y: Nat}
point = @{x: 3, y: 4}
```

Loading a redefinition also reparses the code UCM pulls in from the codebase, including its comments.

``` unison
(defn inc (n) (Nat.+ n 2))
(def changed (twice (pick @{y: 4, x: 3})))
> changed
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  Also typechecking, from the codebase: twice. They use what
  this file redefines, so they are part of the file now, and
  `update` saves them rebuilt on the new definition.

  + changed : Nat
  ~ inc   : Nat -> Nat
  ~ twice : Nat -> Nat

  + (added), ~ (modified)

  Run `update` to apply these changes to your codebase.

    3 | > changed
          ⧩
          47
```

``` ucm
scratch/main> update

  Okay, I'm searching the branch for code that needs to be
  updated...

  Done.
```

``` unison :hide

```

``` ucm
scratch/main> syntax.set basison

scratch/main> edit.to basison.u pick point

  ☝️

  I added 2 definitions to the top of basison.u

  You can edit them there, then run `update` to replace the
  definitions currently in this namespace.

scratch/main> load basison.u

  Loading changes detected in basison.u.

  No changes found.
```

``` unison :added-by-ucm basison.u
pick AS @{x: Nat, y: Nat} -> Nat
FUNCTION pick(r)
  RETURN SELECT CASE r
    CASE @{x: first, y: second}:
      first Nat.+ second Nat.* 10
  END SELECT
END FUNCTION

point AS @{x: Nat, y: Nat}
LET point = @{x: 3, y: 4}
```

``` unison :hide

```

``` ucm
scratch/main> syntax.set rubascal

scratch/main> edit.to rubascal.u pick point

  ☝️

  I added 2 definitions to the top of rubascal.u

  You can edit them there, then run `update` to replace the
  definitions currently in this namespace.

scratch/main> load rubascal.u

  Loading changes detected in rubascal.u.

  No changes found.
```

``` unison :added-by-ucm rubascal.u
pick : @{x: Nat, y: Nat} -> Nat
def pick(r)
  case r
    when @{x: first, y: second} then
      first Nat.+ second Nat.* 10
  end
end

point : @{x: Nat, y: Nat}
point := @{x: 3, y: 4}
```
