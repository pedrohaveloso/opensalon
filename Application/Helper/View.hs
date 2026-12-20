module Application.Helper.View where

import IHP.ViewPrelude

icon :: Text -> Text -> Html
icon name classes =
  [hsx|
    <svg
      class={classes}
      fill="none"
      stroke="currentColor"
      stroke-width="2"
      stroke-linecap="round"
      stroke-linejoin="round"
      aria-hidden="true"
    >
      <use href={assetPath "/lucide-sprite.svg" <> "#" <> name}/>
    </svg>
  |]
