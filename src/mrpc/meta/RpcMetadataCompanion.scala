package halotukozak.mrpc
package meta

import language.experimental.captureChecking
import language.experimental.separationChecking

import halotukozak.made.{Done, Made}
import halotukozak.mrpc.derive.RpcNames
import halotukozak.commons.containsOnly

/**
 * User-facing metadata entry point, mirroring commons `RpcMetadataCompanion`. A concrete metadata
 * class's COMPANION mixes this in, parameterized by the metadata type constructor `M[_]`, to expose
 * `materialize[Real]: M[Real]` — the metadata-class-param-driven derivation.
 *
 * Example (research §"Code Examples"):
 * {{{
 *   final case class TraitMeta[T](
 *     @reifyName name: String,
 *     @rpcMethodMetadata @multi methods: List[MethodMeta[?]],
 *   )
 *   object TraitMeta extends RpcMetadataCompanion[TraitMeta]
 *   // ...
 *   val md: TraitMeta[SampleApi] = TraitMeta.materialize[SampleApi]
 * }}}
 *
 * The macro reads `M`'s primary-constructor params, classifies each by its steering annotation, and
 * fills it from the real trait's `halotukozak.made.Done` structure — reusing `RpcName.computeAll` for resolved
 * names so metadata names cannot drift from the engine's.
 */
trait RpcMetadataCompanion[M[_]]:
  inline def materialize[Real: {Done.Of as done}](using made: Made.Of[M[Real]]): M[Real] =
    halotukozak.mrpc.derive.MetadataDerivation
      .impl[M, Real, done.Operations](done.operations, RpcNames.materialize[Real])(using containsOnly.refl)

  /** Lowest priority so a `Fallback[M[Real]]` never out-competes a normal `given M[Real]`. Mirrors commons `MetadataCompanion.fromFallback`. */
  given fromFallback[Real](using fallback: halotukozak.mrpc.Fallback[M[Real]]): M[Real] = fallback.value
