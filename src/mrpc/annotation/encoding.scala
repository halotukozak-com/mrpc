package halotukozak.mrpc.annotation

import language.experimental.captureChecking

import halotukozak.made.annotation.MetaAnnotation

/** Value IS the raw type, bypassing the codec. Mirrors commons `verbatim`. */
final class verbatim extends MetaAnnotation
