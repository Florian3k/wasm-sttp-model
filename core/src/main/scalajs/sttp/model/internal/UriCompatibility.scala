package sttp.model.internal

// import org.scalajs.dom.experimental.URL

// import scala.scalajs.js.URIUtils

private[sttp] object UriCompatibility {
  def encodeDNSHost(s: String): String = {
    // the URL class IDN formats and escapes the host
    // WASM-TODO
    throw new NotImplementedError("encodeDNSHost")
  }

  def encodeQuery(s: String, enc: String): String = {
    val result = new StringBuilder()
    s.foreach { char =>
      if (isUnreserved(char)) {
        result.append(char)
      } else if (char.toInt < 128) {
        // ASCII character - percent encode it
        val byte = char.toInt
        result.append('%')
        result.append(toHex((byte >> 4) & 0xF))
        result.append(toHex(byte & 0xF))
      }
      // Skip non-ASCII characters
      // WASM-TODO
    }
    result.toString()
  }

  def encodeBodyPart(s: String, enc: String): String = encodeQuery(s, enc)

  private def isUnreserved(char: Char): Boolean = {
    (char >= 'A' && char <= 'Z') ||
    (char >= 'a' && char <= 'z') ||
    (char >= '0' && char <= '9') ||
    char == '-' || char == '_' || char == '.' || char == '~'
  }

  private def toHex(value: Int): Char = {
    if (value < 10) ('0'.toInt + value).toChar
    else ('A'.toInt + (value - 10)).toChar
  }
}
