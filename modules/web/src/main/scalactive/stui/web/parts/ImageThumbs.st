<script lang="scala">
import stui.web.*

import java.util.UUID

// 投稿の画像が 2 枚以上のとき、本文の下に小さく並べる（MessageImages）. 押すと拡大し、前後の画像にも移れる. たたんでいれば出さない.
// 中身は v-html で描くので、画像の見た目は style.css の .thumbs に書く.
case class Props(messageId: UUID, html: String)

def show(props: Props) = computed { props.html.nonEmpty && !ImageFold.folded(props.messageId.toString) }
</script>

<template>
  <div v-if="show(props)" class="thumbs" v-html="props.html" v-rich="props.html"></div>
</template>
