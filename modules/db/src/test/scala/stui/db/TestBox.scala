package stui.db

/** テストで使う秘密の値の暗号化（APP_SECRET の鍵. 32 文字以上）. */
object TestBox {
  val secret: String = "test-app-secret-0123456789-abcdef"
  val box: stui.auth.SecretBox = stui.auth.SecretBox(secret)
}
