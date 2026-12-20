module Web.View.Layout where

import Application.Helper.Format
import Application.Helper.View
import Application.Theme (themeStyle)
import Generated.Types
import IHP.ViewPrelude
import Web.Routes ()
import Web.Types

newtype SiteContext = SiteContext {settings :: SalonSetting}

siteLayout :: SiteContext -> Html -> Html
siteLayout site content =
  documentLayout
    site
    [hsx|
      <div class="flex min-h-dvh flex-col">
        <a href="#content" class="btn btn-primary sr-only focus:not-sr-only focus:absolute focus:z-20">Ir para o conteúdo</a>

        <header class="border-b border-base-300 bg-base-100">
          <nav class="mx-auto flex max-w-6xl flex-wrap items-center gap-x-6 gap-y-1 px-4 py-3" aria-label="Principal">
            {salonBrand site}

            <div class="ml-auto flex flex-wrap items-center gap-1">
              <a href={ServicesAction} class="btn btn-ghost">Serviços</a>
              {accountLinks}
            </div>
          </nav>
        </header>

        <main id="content" class="mx-auto w-full max-w-6xl flex-1 px-4 py-8">
          {renderFlashMessages}
          {content}
        </main>

        <footer class="mt-12 border-t border-base-300 bg-base-100">
          <div class="mx-auto flex max-w-6xl flex-wrap gap-x-8 gap-y-2 px-4 py-8">
            <strong>{site.settings.salonName}</strong>
            {when (site.settings.address /= "") address}
            {when (site.settings.phone /= "") (phoneLink site.settings.phone)}
          </div>
        </footer>
      </div>
    |]
  where
    address = [hsx|<span>{site.settings.address}</span>|]

accountLinks :: Html
accountLinks = case currentUserOrNothing @User of
  Nothing ->
    [hsx|
      <a href={NewSessionAction} class="btn btn-ghost">Entrar</a>
      <a href={NewAppointmentAction} class="btn btn-primary">Agendar</a>
    |]
  Just user ->
    [hsx|
      {when (user.accessRole == Customer) customerLinks}
      <a href={EditProfileAction} class="btn btn-ghost">Meus dados</a>
      {logoutButton "btn btn-ghost"}
    |]
  where
    customerLinks =
      [hsx|
        <a href={AppointmentsAction} class="btn btn-ghost">Meus agendamentos</a>
        <a href={NewAppointmentAction} class="btn btn-primary">Agendar</a>
      |]

logoutButton :: Text -> Html
logoutButton buttonClass =
  [hsx|
    <form method="POST" action={DeleteSessionAction}>
      <button type="submit" class={buttonClass}>Sair</button>
    </form>
  |]

salonBrand :: SiteContext -> Html
salonBrand site =
  [hsx|
    <a href="/" class="flex items-center gap-3 font-display text-xl font-bold text-brand">
      {forEach site.settings.logoUrl renderLogo}
      {site.settings.salonName}
    </a>
  |]
  where
    renderLogo logoUrl = [hsx|<img src={logoUrl} alt="" class="h-10 w-auto max-w-32 object-contain"/>|]

phoneLink :: Text -> Html
phoneLink phone = [hsx|<a href={"tel:+55" <> phone} class="text-link">{formatPhone phone}</a>|]

documentLayout :: SiteContext -> Html -> Html
documentLayout site body =
  [hsx|
    <!DOCTYPE html>
    <html lang="pt-BR">
      <head>
        <meta charset="utf-8"/>
        <meta name="viewport" content="width=device-width, initial-scale=1"/>
        <meta name="description" content={site.settings.description}/>
        <meta property="og:title" content={site.settings.salonName}/>
        <meta property="og:type" content="website"/>
        <meta property="og:description" content={site.settings.description}/>
        {autoRefreshMeta}

        <title>{pageTitleOrDefault site.settings.salonName}</title>

        <link rel="stylesheet" href={assetPath "/app.css"}/>
        {scripts}
      </head>
      <body style={themeStyle site.settings}>{body}</body>
    </html>
  |]

scripts :: Html
scripts =
  [hsx|
    {when isDevelopment devScripts}
    <script src={assetPath "/vendor/morphdom-umd.min.js"}></script>
    <script src={assetPath "/vendor/turbolinks.js"}></script>
    <script src={assetPath "/vendor/turbolinksInstantClick.js"}></script>
    <script src={assetPath "/vendor/turbolinksMorphdom.js"}></script>
    <script src={assetPath "/helpers.js"}></script>
    <script src={assetPath "/ihp-auto-refresh.js"}></script>
    <script src={assetPath "/app.js"}></script>
  |]

devScripts :: Html
devScripts = [hsx|<script id="livereload-script" src={assetPath "/livereload.js"} data-ws={liveReloadWebsocketUrl}></script>|]
