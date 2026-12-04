package halotukozak.mrpc.annotation

import language.experimental.captureChecking
import language.experimental.separationChecking

import halotukozak.made.annotation.MetaAnnotation

/** Value IS the raw type, bypassing the codec. Mirrors commons `verbatim`. */
final class verbatim extends MetaAnnotation
