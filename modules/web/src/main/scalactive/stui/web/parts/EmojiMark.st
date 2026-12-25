<script lang="scala">
import stui.web.*

// 絵文字 1 つ（文字の絵文字か、カスタム絵文字の :名前:）. カスタム絵文字は、文字の大きさに合わせた画像で出す.
case class Props(e: String)
</script>

<template>
  <img v-if="Emojis.image(props.e).isDefined" :src='Emojis.image(props.e).getOrElse("")' :alt="props.e" class="emark">
  <template v-else>{{ props.e }}</template>
</template>
