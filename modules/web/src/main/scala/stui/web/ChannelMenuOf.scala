package stui.web

import stui.shared.ChannelDto

/** チャンネルのメニュー（サイドバーの「⋯」）の中身. actions は文言と、押したときに行うこと. */
final case class ChannelMenuOf(channel: ChannelDto, actions: List[(String, () => Unit)])
