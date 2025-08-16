import json.JsonEncoder, json.JsonEncoder.*

case class Book(name: String, pages: Int, read: Boolean) derives JsonEncoder

case class Library(name: String, zipcode: Int, books: List[Book])
    derives JsonEncoder

@main def main =
  val library = Library(
    name = "Central Library",
    zipcode = 12345,
    books = List(
      Book("1984", 328, read = true),
      Book("Brave New World", 268, read = false),
      Book("Fahrenheit 451", 194, read = true)
    )
  )

  println(library.stringify)
  println(library.toJson)
