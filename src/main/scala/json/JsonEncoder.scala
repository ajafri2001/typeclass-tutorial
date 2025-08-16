package json

import deriving.Mirror
import compiletime.*

enum JsonExpression:
  case JsonNull
  case JsonString(value: String)
  case JsonInt(value: Int)
  case JsonBool(value: Boolean)
  case JsonArray(value: List[JsonExpression])
  case JsonObject(value: Map[String, JsonExpression])

object JsonExpression:
  extension (json: JsonExpression)
    def stringify: String =
      json match
        case JsonNull          => "null"
        case JsonString(value) => s""""$value""""
        case JsonInt(value)    => value.toString
        case JsonBool(value)   => value.toString
        case JsonArray(value)  => value.map(_.stringify).mkString("[", ",", "]")
        case JsonObject(value) =>
          value
            .map((key, value) => "\"" + key + "\":" + value.stringify)
            .mkString("{", ",", "}")

import JsonExpression.*

trait JsonEncoder[A]:
  def encode(value: A): JsonExpression

object JsonEncoder:
  extension [A](value: A)(using jsonEncoder: JsonEncoder[A])
    def toJson: JsonExpression =
      jsonEncoder.encode(value)
    def stringify: String = toJson.stringify

  given JsonEncoder[Int] = (value: Int) => JsonInt(value)
  given JsonEncoder[String] = (value: String) => JsonString(value)
  given JsonEncoder[Boolean] = (value: Boolean) => JsonBool(value)

  given [A](using encoder: JsonEncoder[A]): JsonEncoder[List[A]] =
    (value: List[A]) =>
      JsonArray(
        value.map(encoder.encode)
      )

  inline def jsonTuple[E <: Tuple, L <: Tuple](
      elements: E
  ): Map[String, JsonExpression] =
    inline (elements, erasedValue[L]) match
      case (EmptyTuple, EmptyTuple) => Map.empty
      case (ele: (eleHead *: eleTail), lab: (labelHead *: labelTail)) =>
        val (head *: tail) = ele
        val label = constValue[labelHead]
        val value = summonInline[JsonEncoder[eleHead]].encode(head)
        jsonTuple[eleTail, labelTail](tail) + ("" + label -> value)

  inline def derived[A <: Product](using
      mirror: Mirror.ProductOf[A]
  ): JsonEncoder[A] =
    (value: A) =>
      val valueTuple = Tuple.fromProductTyped(value)
      val mapRepresentation =
        jsonTuple[mirror.MirroredElemTypes, mirror.MirroredElemLabels](
          valueTuple
        )
      JsonObject(mapRepresentation)
