# Capture checking

Capture checking is switched on per file, with

```scala
import language.experimental.captureChecking
```

right after the `package` clause, in sources and tests alike. Separation checking is switched on the same way, with
`import language.experimental.separationChecking` next to it (Scala 3.9.0 needs both). There is no global `-language:experimental.captureChecking`
flag: a file that cannot be checked yet stays out, with a comment at its top saying why, and is listed below.

Checked with the Scala version in `project.scala` (3.9.0-RC4). Every file not listed here has capture checking and separation checking on.

## Files without capture checking

### Sources

| File | Reason |
|------|--------|
| `src/mrpc/conv/AsRaw.scala` | [Instances that capture functions](#instances-that-capture-functions) |
| `src/mrpc/conv/AsReal.scala` | [Instances that capture functions](#instances-that-capture-functions) |
| `src/mrpc/conv/AsRawReal.scala` | [Instances that capture functions](#instances-that-capture-functions) |
| `src/mrpc/derive/AsRawDerivation.scala` | [Instances that capture functions](#instances-that-capture-functions) |
| `src/mrpc/derive/Handler.scala` | [Scaladoc cannot render capture-checked function aliases](#scaladoc-cannot-render-capture-checked-function-aliases) |
| `src/mrpc/derive/MetadataDerivation.scala` | [`containsOnly` given override is by-name](#containsonly-given-override-is-by-name) |

### Tests

| File | Reason |
|------|--------|
| `test/mrpc/McodecSpikeTest.scala` | [made derivations do not type](#made-derivations-do-not-type) |
| `test/mrpc/annotation/AnnotationCaptureSuite.scala` | [made derivations do not type](#made-derivations-do-not-type) |
| `test/mrpc/codec/LeafCodecSuite.scala` | [made derivations do not type](#made-derivations-do-not-type) |
| `test/mrpc/derive/AbstractRawSummonSpike.scala` | [made derivations do not type](#made-derivations-do-not-type) |
| `test/mrpc/derive/SampleApi.scala` | [made derivations do not type](#made-derivations-do-not-type) |
| `test/mrpc/meta/CompositeMetadataSuite.scala` | [made derivations do not type](#made-derivations-do-not-type) |
| `test/mrpc/meta/MadeAnnotationSmokeSuite.scala` | [made derivations do not type](#made-derivations-do-not-type) |
| `test/mrpc/meta/MetadataStrategySuite.scala` | [made derivations do not type](#made-derivations-do-not-type) |
| `test/mrpc/meta/MetadataSuite.scala` | [made derivations do not type](#made-derivations-do-not-type) |
| `test/mrpc/meta/MultiCollectionSuite.scala` | [made derivations do not type](#made-derivations-do-not-type) |
| `test/mrpc/meta/TupleConstructionSpikeSuite.scala` | [made derivations do not type](#made-derivations-do-not-type) |
| `test/mrpc/meta/TypedMetadataSuite.scala` | [made derivations do not type](#made-derivations-do-not-type) |
| `test/mrpc/parity/CommonsParitySuite.scala` | [made derivations do not type](#made-derivations-do-not-type) |
| `test/mrpc/parity/GoldenFixtureSuite.scala` | [made derivations do not type](#made-derivations-do-not-type) |
| `test/mrpc/transport/InMemoryTransportSuite.scala` | [made derivations do not type](#made-derivations-do-not-type) |

## Files with capture checking but without separation checking

| File | Reason |
|------|--------|
| `test/mrpc/derive/LoopbackSuite.scala` | [Mutable variable in a class that is not `Stateful`](#mutable-variable-in-a-class-that-is-not-stateful) |

## Reasons

### Instances that capture functions

`AsRaw.makeLazy`, `AsReal.makeLazy`, `AsRawReal.create` and the `RawRpc` built in `AsRawDerivation` return a new
instance that closes over the functions or by-name arguments passed in. Under capture checking the declared result
types (`AsRaw[Raw, Real]`, `RawRpc[Raw]`, ...) admit no captures:

```
Found:    AsRaw[Raw^'s1, Real^'s2]^{conv}
Required: AsRaw[Raw, Real]
Note that capability `conv` cannot flow into capture set {}.
```

Checking these files means stating the captures in the API, or declaring the traits as capabilities. Both change
public signatures, so they are left for a separate change. mcodec's codec factories are left out for the same reason.

### `containsOnly` given override is by-name

`MetadataDerivation` builds a `new Trait { ... }` that overrides the trait's `Ops containsOnly DoneOperation` given.
Under capture checking the overriding given gets the by-name type `-> Ops containsOnly DoneOperation`, which is
rejected:

```
error overriding given instance given_containsOnly_Ops_DoneOperation in trait Trait of type Ops containsOnly DoneOperation;
  given instance given_containsOnly_Ops_DoneOperation of type -> Ops containsOnly DoneOperation needs to be a stable, immutable value
```

### Scaladoc cannot render capture-checked function aliases

`Handler.scala` compiles under capture checking, but Scaladoc (which CI runs) then fails on the opaque aliases
`EmptyHandler = () => Any` and `NonEmptyHandler = ArgsOf[Plan] => Any`:

```
Cannot emit function arrow: expected a (Context)Function* or Impure(Context)Function*, but got: Handler$package.EmptyHandler
```

### made derivations do not type

These files use made's derivations (`Made.derived`, `Done` for RPC operations). Inlined into a capture-checked file,
the anonymous `Made.Product` / `Done` / `InputElem` instances they build get a capture set, and no longer conform to
the refined types the derivation declares:

```
Found:    Object with halotukozak.made.Done {...}^'s2
Required: halotukozak.made.Done{ ... }
```

So any capture-checked file that derives RPC metadata, made mirrors or codecs stays out, and so would a user file
that does. It belongs with the made and mcodec findings (halotukozak-com/made#208, halotukozak-com/mcodec#173).

### Mutable variable in a class that is not `Stateful`

`LoopbackSuite` has `private var pinged: Boolean = false`: `Mutable variable pinged is defined in a class that does not
extend Stateful or Mutable. The variable needs to be annotated with untrackedCaptures to allow this.`
