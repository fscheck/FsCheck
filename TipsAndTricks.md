# Tips and Tricks

## Properties of functions

Perhaps surprisingly, FsCheck can generate random functions, `Func` and `Action`s. As a result, it can check properties of
functions. For example, we can check associativity of function composition as follows:

```fsharp
let associativity (x:int) (f:int->float,g:float->char,h:char->int) = ((f >> g) >> h) x = (f >> (g >> h)) x
Check.Quick associativity
```

```
Ok, passed 100 tests.
```

FsCheck can generate all functions with a target type that it can generate. In addition, the functions are pure and total -
the former means that if you give a generated function the same value as input, it will keep returning that same value as output,
no matter how many times you call it. The latter means that the function does not throw any exceptions and always terminates.

If a counter-example is found, function values will be displayed as `<func>`. However, FsCheck can show
you the generated function in more detail, if you ask it to generate a `Function` type, which has an embedded "real" function.
FsCheck can even shrink `Function`s. For example:

```fsharp
let mapRec (Fun f) (l:list<int>) =
  not l.IsEmpty ==>
      lazy (List.map f l = ((*f <|*) List.head l) :: List.map f (List.tail l))
Check.Quick mapRec
```

```
Falsifiable, after 1 test (3 shrinks) (13775648060199488008,10017700046108786783). 
Last step was invoked with size of 3 and seed of (10263383702915984412,14508282883313393195):
Original:
{ -1->0; 0->0; 1->0 }
[1; -1; -1]
Shrunk:
{ -1->0; 0->0; 1->0 }
[1]
with exception:
System.Exception: Expected true, got false.
```

The type `Function<'a,'b>` - here deconstructed using the single case active pattern `Fun` -
records a map of all the arguments it was called with, and the result it produced.
In your properties, you can extract the actual function by pattern matching as in the example.
`Function` is used to print the function, and also to shrink it.

## Use pattern matching instead of forAll to use custom generators

To define a generator that generates a subset of the normal range of values for an existing type,
say all the even ints, it makes properties more readable if you define a single-case union
case, and register a generator for the new type:

```fsharp
type EvenInt = EvenInt of int with
  static member op_Explicit(EvenInt i) = i

type ArbitraryModifiers =
    static member EvenInt() = 
        ArbMap.defaults
        |> ArbMap.arbitrary<int> 
        |> Arb.filter (fun i -> i % 2 = 0) 
        |> Arb.convert EvenInt int
        
let ``generated even ints should be even`` (EvenInt i) = i % 2 = 0
Check.One(Config.Quick.WithArbitrary([typeof<ArbitraryModifiers>]), ``generated even ints should be even``)
```

```
Ok, passed 100 tests.
```

This example builds on the default `int` Arbitrary instance in three steps:

1. `ArbMap.defaults |> ArbMap.arbitrary<int>` retrieves the default instance.
2. `Arb.filter` keeps only even values, filtering both generated values and shrinks.
3. `Arb.convert` wraps the values in `EvenInt`, preserving the mapped shrink behavior.

The static member returns `Arbitrary<EvenInt>`. Passing its containing type to
`Config.WithArbitrary` registers it for this check; FsCheck discovers the instance from the member's return type.

It's now easy to define custom shrink functions as well.

FsCheck uses this pattern frequently, e.g. `NonNegativeInt`, `PositiveInt`, `StringWithoutNullChars` etc. The default
Arbitrary instances are available through `ArbMap.defaults`; for example,
`ArbMap.defaults |> ArbMap.arbitrary<int>` retrieves the default `Arbitrary<int>`.

Also, for these kinds of generators, the `Arb.filter`, `Arb.convert` and `Arb.mapFilter` functions will come in handy.

## An equality comparison that prints the left and right sides of the equality

Properties commonly check for equality. If a test case fails, FsCheck prints the counterexample, but
sometimes it is useful to print the left and right side of the comparison, especially if you
do some complicated calculations with the generated arguments first. To make this easier, you can
define your own labelling equality combinator:

```fsharp
let (.=.) left right = left = right |> Prop.label (sprintf "%A = %A" left right)

let testCompare (i:int) (j:int) = 2*i+1  .=. 2*j-1
Check.Quick testCompare
```

```
Falsifiable, after 1 test (1 shrink) (5301434665401854297,8786177927654742761). 
Last step was invoked with size of 2 and seed of (65270486595723178,13571909473761758347):
Label of failing property: 1 = -1
Original:
0
2
Shrunk:
0
0
with exception:
System.Exception: Expected true, got false.
```

Of course, you can do this for any operator or function that you often use.

## Some ways to run FsCheck tests

* By adding properties and generators to an fsx file in your project. It's easy to execute, just press 
ctrl-a and alt-enter, and the results are displayed in F# Interactive. Be careful when referencing dlls
that are built in your solution; Versions of F# Interactive earlier than 3.1.2 will lock those for the remainder of the session,
and you won't be able to build until you quit the session. One solution is to include the source files
instead of the dlls, but that makes the process slower. Useful for smaller projects. Difficult to debug though.
* By making a separate console application. Easy to debug, and no annoying locks on assemblies. Your best option 
if you use only FsCheck for testing and your properties span multiple assemblies.
* By using another unit testing framework. Useful if you have a mixed FsCheck/unit testing approach 
(some things are easier to check using unit tests, and vice versa), and you like a graphical runner.
Depending on what unit testing framework you use, you may get good integration with Visual Studio for free. Also have a look
at some of the existing integrations with test runners like Xunit.NET, NUnit, Fuchu.

## Testing mutable types without using Command or StateMachine

For some relatively simple mutable types you might feel more comfortable just writing straightforward FsCheck properties without
using the `Command` or `StateMachine` API. This is certainly possible, but for shrinking FsCheck assumes that it can
re-execute the same test multiple times without the inputs changing. If you call methods or set properties on a generated object
that affect its state, this assumption does not hold and you'll see some weird results.

The simplest way to work around this is not to write a generator for your mutable object at all, but instead write an FsCheck property
that takes all the values necessary to construct the object, and then simply construct the object in the beginning of your test. For example, suppose we want to test
a mutable list:

```fsharp
let testMutableList =
    Prop.forAll (Arb.fromGen(Gen.choose (1,10))) (fun capacity -> 
        let underTest = new System.Collections.Generic.List<int>(capacity)
        Prop.forAll (ArbMap.defaults |> ArbMap.arbitrary<int[]>) (fun itemsToAdd ->
            underTest.AddRange(itemsToAdd)
            underTest.Count = itemsToAdd.Length))
```

Prop.ForAll(Gen.Choose(1, 10).ToArbitrary(), ArbMap.Default.ArbFor<int[]>(),(capacity, itemsToAdd) => {
    var underTest = new List<int>(capacity);
    underTest.AddRange(itemsToAdd);
    return underTest.Count == itemsToAdd.Length;
})
.QuickCheck();
This works, as a bonus you get shrinking for free.

If you do want to write a generator for your mutable type, this can be made to work but if
you mutate a generated object during a test, either:

* Disable shrinking, typically by wrapping all types into `DontShrink`; or
* Clone or otherwise 'reset' the generated mutable object at the beginning or end of every test.

## Replaying a failed test

When you have a failed test, it's often useful for debugging to be able to replay exactly those inputs. For this reason, FsCheck displays the
seed of its pseudo-random number generator when a test fails. Look for the bit of text that looks like: `(StdGen (1145655947,296144285))`.

To replay this test, which should have the exact same output, use the `Replay` field on `Config`:

```fsharp
Check.One(Config.Quick.WithReplay(1145655947UL,296144285UL), fun x -> abs x >= 0)
```

In C#:

Prop.ForAll((int x) => Math.Abs(x) >= 0)
    .Check(Config.Quick.WithReplay(1145655947UL, 296144285UL));
## Checking properties in parallel

FsCheck can evaluate properties in parallel.
This feature may be useful to speed-up your cpu-heavy properties and custom arbitraries.
Also this is invaluable for running asynchronous propertiess, i.e. when you are doing asynchronous IO inside prop.
Don't forget to wrap your property in `Task` or `Async` in that case.

To run a property in parallel, use the `ParallelRunConfig` field on `Config`:

```fsharp
Check.One(
    Config.Quick.WithParallelRunConfig({ MaxDegreeOfParallelism = System.Environment.ProcessorCount }),
     fun x -> abs x >= 0
)
```

`System.Environment.ProcessorCount` is a good default for cpu-bound work.
For io-bound work it's usually enough to set `ParallelRunConfig` to 1.

```fsharp
Check.One(
    Config.Verbose.WithParallelRunConfig({ MaxDegreeOfParallelism = 1 } ),
    fun (x:int) -> 
        async { 
            do! Async.Sleep (abs x)
            return true
        }
)
```
