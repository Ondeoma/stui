package stui.core

/** 音声のファイルの種類を、先頭のバイトで決める（送られた Content-Type やファイル名は信じない）. */
object AudioType {

  /** 判定に要る長さ. */
  val HeadBytes = 12

  def detect(head: Array[Byte]): Option[String] = {
    def at(i: Int, s: String): Boolean = head.length >= i + s.length &&
      s.indices.forall(k => head(i + k) == s(k).toByte)
    def byte(i: Int): Int = if head.length > i then head(i) & 0xff else -1
    if at(0, "RIFF") && at(8, "WAVE") then Some("audio/wav")
    else if at(0, "OggS") then Some("audio/ogg")
    else if at(4, "ftyp") then Some("audio/mp4")
    else if at(0, "ID3") then Some("audio/mpeg")
    // MPEG の同期（11 ビットの 1）. レイヤーが 0 なら AAC（ADTS）
    else if byte(0) == 0xff && (byte(1) & 0xe0) == 0xe0 && byte(1) >= 0 then
      Some(if (byte(1) & 0x06) == 0 then "audio/aac" else "audio/mpeg")
    else None
  }
}
