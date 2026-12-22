# A request made with arguments pending, under an affine handler

`f` is a function whose body is a request, so `g 1 2` (with `g = f`, a function value, so that
nothing rewrites the call) makes the request with `2` pending: the request's result, a
function, is applied to it. An affine handler (one whose cases never resume, or resume once
in tail position under the same handler) runs a case in place, under a `Local` frame that
saves the pending arguments, and delivers the result through that frame. The frame used to
restore the arguments without applying the result to them, so the value went on to the frame
below with the arguments left on the stack: a handler closure came back instead of `3`, or a
garbage number instead of `1003`.

``` ucm :hide
scratch/main> builtins.mergeio
```

``` unison
structural ability Ask where
  askFn : Nat ->{Ask} (Nat -> Nat)

f : Nat ->{Ask} Nat -> Nat
f n = Ask.askFn n

inTail : '{Ask} Nat
inTail = do
  g = f
  g 1 2

inBinding : '{Ask} Nat
inBinding = do
  g = f
  a = g 1 2
  a Nat.+ 1000

-- never resumes (affine)
abort : Request {Ask} Nat -> Nat
abort = cases
  { r } -> r
  { Ask.askFn n -> k } -> 77

-- resumes in tail position under the same handler (affine)
deep : Request {Ask} Nat -> Nat
deep = cases
  { r } -> r
  { Ask.askFn n -> k } -> handle k (j -> n Nat.+ j) with deep

-- resumes under another handler (not affine: the continuation is captured)
once : Request {Ask} Nat -> Nat
once = cases
  { r } -> r
  { Ask.askFn n -> k } -> handle k (j -> n Nat.+ j) with abort

> (handle inTail() with abort, handle inBinding() with abort)
> (handle inTail() with deep, handle inBinding() with deep)
> (handle inTail() with once, handle inBinding() with once)
```

``` ucm :added-by-ucm
  Loading changes detected in scratch.u.

  + structural ability Ask

  + abort     : Request {Ask} Nat -> Nat
  + deep      : Request {Ask} Nat -> Nat
  + f         : Nat ->{Ask} Nat -> Nat
  + inBinding : '{Ask} Nat
  + inTail    : '{Ask} Nat
  + once      : Request {Ask} Nat -> Nat

  Run `update` to apply these changes to your codebase.

    36 | > (handle inTail() with abort, handle inBinding() with abort)
           ⧩
           (77, 77)

    37 | > (handle inTail() with deep, handle inBinding() with deep)
           ⧩
           (3, 1003)

    38 | > (handle inTail() with once, handle inBinding() with once)
           ⧩
           (3, 1003)
```
