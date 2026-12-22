module Web.View.Layout where

import Application.Account (isTeamMember)
import Application.EmailConfirmation (hasConfirmedEmail)
import Application.Helper.Controller (homePathOf)
import Application.Helper.Format
import Application.Helper.View
import Application.Theme (themeStyle)
import Generated.Types
import IHP.ViewPrelude
import Web.Routes ()
import Web.Types

data SiteContext = SiteContext
  { settings :: SalonSetting,
    hasSchedule :: Bool
  }

siteLayout :: SiteContext -> Html -> Html
siteLayout site content =
  documentLayout
    site
    [hsx|
      <div class="flex min-h-dvh flex-col">
        <a href="#content" class="btn btn-primary sr-only focus:not-sr-only focus:absolute focus:z-20">Ir para o conteúdo</a>

        <header class="border-b border-base-300 bg-base-100">
          <nav class="mx-auto flex max-w-6xl flex-wrap items-center gap-x-6 gap-y-1 px-4 py-3" aria-label="Principal">
            {salonBrand site "/"}

            <div class="ml-auto flex flex-wrap items-center gap-1">
              <a href={ServicesAction} class="btn btn-ghost">Serviços</a>
              {accountLinks}
            </div>
          </nav>
        </header>

        <main id="content" class="mx-auto w-full max-w-6xl flex-1 px-4 py-8">
          {renderFlashMessages}
          {forEach (currentUserOrNothing @User) unconfirmedEmailNotice}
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

unconfirmedEmailNotice :: User -> Html
unconfirmedEmailNotice user =
  unless
    (hasConfirmedEmail user)
    [hsx|
      <div class="alert alert-warning mb-6">
        {icon "triangle-alert" "size-5"}
        <span class="min-w-0 break-words">Confirme seu e-mail pelo link que enviamos para {user.email}.</span>
        <form method="POST" action={ResendEmailConfirmationAction} class="sm:ml-auto">
          <button type="submit" class="btn btn-surface btn-sm">Reenviar e-mail</button>
        </form>
      </div>
    |]

accountLinks :: Html
accountLinks = case currentUserOrNothing @User of
  Nothing ->
    [hsx|
      <a href={NewSessionAction} class="btn btn-ghost">Entrar</a>
      <a href={NewAppointmentAction} class="btn btn-primary">Agendar</a>
    |]
  Just user
    | isTeamMember user -> [hsx|<a href={homePathOf user} class="btn btn-primary">Voltar ao painel</a>|]
    | otherwise ->
        [hsx|
          <a href={AppointmentsAction} class="btn btn-ghost">Meus agendamentos</a>
          <a href={NewAppointmentAction} class="btn btn-primary">Agendar</a>
          <a href={EditProfileAction} class="btn btn-ghost">Meus dados</a>
          {logoutButton "btn btn-ghost"}
        |]

logoutButton :: Text -> Html
logoutButton buttonClass =
  [hsx|
    <form method="POST" action={DeleteSessionAction}>
      <button type="submit" class={buttonClass}>Sair</button>
    </form>
  |]

panelLayout :: SiteContext -> Html -> Html
panelLayout site content =
  documentLayout
    site
    [hsx|
      <div class="drawer lg:drawer-open">
        <input id="panel-menu" type="checkbox" class="drawer-toggle" aria-label="Abrir menu"/>

        <div class="drawer-content min-w-0">
          <div class="flex items-center gap-3 border-b border-base-300 bg-base-100 px-4 py-2 lg:hidden">
            <label for="panel-menu" class="btn btn-ghost btn-square">{icon "menu" "size-6"}</label>
            <strong class="font-display text-lg">{site.settings.salonName}</strong>
          </div>

          <main id="panel-content" class="mx-auto max-w-6xl px-4 py-6 lg:px-8 lg:py-8">
            {renderFlashMessages}
            {forEach (currentUserOrNothing @User) unconfirmedEmailNotice}
            {content}
          </main>
        </div>

        <div class="drawer-side z-20">
          <label for="panel-menu" class="drawer-overlay" aria-label="Fechar menu"></label>

          <nav class="flex min-h-full w-64 flex-col gap-1 border-r border-base-300 bg-base-100 p-4" aria-label="Painel">
            <div class="mb-4">{salonBrand site panelHome}</div>
            {forEach (panelLinks site) renderPanelLink}

            <div class="mt-auto border-t border-base-300 pt-3">
              {renderPanelLink ("user-round", "Meus dados", pathTo EditProfileAction)}
              {logoutButton "panel-link w-full cursor-pointer"}
            </div>
          </nav>
        </div>
      </div>
    |]
  where
    panelHome = maybe "/" homePathOf (currentUserOrNothing @User)

type PanelLink = (Text, Text, Text)

panelLinks :: (?request :: Request) => SiteContext -> [PanelLink]
panelLinks site =
  (if isAdmin then adminPanelLinks else []) <> [("clock", "Minha agenda", pathTo ScheduleAction) | site.hasSchedule]
  where
    isAdmin = maybe False (\user -> user.accessRole == Admin) (currentUserOrNothing @User)

adminPanelLinks :: [PanelLink]
adminPanelLinks =
  [ ("layout-dashboard", "Início", pathTo AdminDashboardAction),
    ("calendar", "Agendamentos", pathTo AdminAppointmentsAction),
    ("users-round", "Clientes", pathTo AdminCustomersAction),
    ("scissors", "Serviços", pathTo AdminServicesAction),
    ("contact", "Profissionais", pathTo AdminProfessionalsAction),
    ("store", "Funcionamento", pathTo AdminEditBusinessHoursAction),
    ("calendar-off", "Folgas", pathTo AdminClosuresAction),
    ("chart-column", "Desempenho", pathTo AdminWeeklyReportAction),
    ("settings", "Site", pathTo AdminEditSettingsAction)
  ]

renderPanelLink :: PanelLink -> Html
renderPanelLink (iconName, label, path) =
  [hsx|
    <a href={path} class="panel-link" aria-current={currentMarker}>
      {icon iconName "size-5"}
      {label}
    </a>
  |]
  where
    isCurrent = if path == pathTo AdminDashboardAction then isActivePath path else isActivePathOrSub path

    currentMarker :: Text
    currentMarker = if isCurrent then "page" else "false"

salonBrand :: SiteContext -> Text -> Html
salonBrand site path =
  [hsx|
    <a href={path} class="flex items-center gap-3 font-display text-xl font-bold text-brand">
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

        <title>{documentTitle}</title>
        {forEach site.settings.faviconUrl renderFavicon}

        <link rel="stylesheet" href={assetPath "/app.css"}/>
        {scripts}
      </head>
      <body style={themeStyle site.settings}>{body}</body>
    </html>
  |]
  where
    documentTitle = maybe site.settings.salonName (\title -> site.settings.salonName <> " | " <> title) pageTitleOrNothing
    renderFavicon faviconUrl = [hsx|<link rel="icon" href={faviconUrl}/>|]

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
