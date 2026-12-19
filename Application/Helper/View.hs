module Application.Helper.View where

import IHP.ViewPrelude

-- Here you can add functions which are available in all your views

-- | Renders a Lucide icon from static/lucide-sprite.svg, e.g. @icon "calendar" "size-5"@.
-- The stroke attributes live here because the sprite's symbols don't carry them,
-- and stroke="currentColor" makes the icon follow the text colour.
icon :: Text -> Text -> Html
icon name classes = [hsx|
    <svg class={classes} fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">
        <use href={assetPath "/lucide-sprite.svg" <> "#" <> name}/>
    </svg>
|]
