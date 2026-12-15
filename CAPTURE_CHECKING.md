# Capture checking

Capture checking is switched on per file, with

```scala
import language.experimental.captureChecking
```

right after the `package` clause, in sources and tests alike. Separation checking is switched on the same way, with
`import language.experimental.separationChecking` next to it (Scala 3.9.0 needs both). There is no global `-language:experimental.captureChecking`
flag: a file that cannot be checked yet stays out, with a comment at its top saying why, and has an issue listed below.

Checked with the Scala version in `project.scala` (3.9.0-RC4). Every file not listed here has capture checking and separation checking on.

## Open items

| Issue | Files | Off |
|-------|-------|-----|
| [#98](https://github.com/halotukozak-com/mrpc/issues/98) | conversion factories (4 sources) | capture checking |
| [#99](https://github.com/halotukozak-com/mrpc/issues/99) | `MetadataDerivation.scala` | capture checking |
| [#100](https://github.com/halotukozak-com/mrpc/issues/100) | `Handler.scala` | capture checking |
| [#101](https://github.com/halotukozak-com/mrpc/issues/101) | tests using made derivations (15 files) | capture checking |
| [#102](https://github.com/halotukozak-com/mrpc/issues/102) | loopback fixtures (3 tests) | separation checking |
