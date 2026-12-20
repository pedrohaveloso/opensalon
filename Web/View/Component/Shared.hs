module Web.View.Component.Shared where

import Application.Helper.View
import Application.Pagination
import IHP.ViewPrelude
import Network.HTTP.Types.URI (renderQuery)
import qualified Network.Wai as Wai

pageHeader :: Text -> Html -> Html
pageHeader title actions =
  [hsx|
    <header class="mb-6 flex min-h-11 flex-wrap items-center justify-between gap-4">
      <h1 class="page-title">{title}</h1>
      <div class="flex flex-wrap gap-2">{actions}</div>
    </header>
  |]

backLink :: Text -> Text -> Html
backLink path label =
  [hsx|
    <a href={path} class="mb-3 inline-flex min-h-11 items-center gap-1.5 font-medium text-brand hover:underline">
      {icon "arrow-left" "size-4"}
      {label}
    </a>
  |]

errorAlert :: Maybe Text -> Html
errorAlert message = forEach message renderAlert
  where
    renderAlert message =
      [hsx|
        <div class="alert alert-error mb-5" role="alert">
          {icon "triangle-alert" "size-5"}
          <span>{message}</span>
        </div>
      |]

emptyState :: Text -> Html -> Html
emptyState title action =
  [hsx|
    <div class="rounded-box border border-dashed border-base-300 bg-base-100 px-6 py-12 text-center">
      <h2 class="section-title">{title}</h2>
      <div class="mt-5 empty:hidden">{action}</div>
    </div>
  |]

actionButton :: Text -> Text -> Text -> Html
actionButton path buttonClass label =
  [hsx|
    <form method="POST" action={path}>
      <button type="submit" class={"btn " <> buttonClass}>{label}</button>
    </form>
  |]

confirmedAction :: Text -> Text -> Text -> Text -> Html
confirmedAction path label question confirmation =
  [hsx|
    <details class="sm:relative">
      <summary class="btn btn-outline">{label}</summary>

      <div class="confirmation">
        <p class="mb-3">{question}</p>
        {actionButton path "btn-neutral btn-block" confirmation}
      </div>
    </details>
  |]

pageNavigation :: ResultPage item -> Html
pageNavigation ResultPage {number, count} =
  unless
    (count == 1)
    [hsx|
    <nav class="mt-5 flex flex-wrap items-center justify-between gap-3" aria-label="Páginas">
      <span class="muted">Página {number} de {count}</span>

      <div class="flex gap-2">
        {when (number > 1) previousLink}
        {when (number < count) nextLink}
      </div>
    </nav>
  |]
  where
    previousLink = [hsx|<a href={pathOfPage (number - 1)} class="btn btn-surface">{icon "chevron-left" "size-4"} Anterior</a>|]
    nextLink = [hsx|<a href={pathOfPage (number + 1)} class="btn btn-surface">Próxima {icon "chevron-right" "size-4"}</a>|]

pathOfPage :: (?request :: Request) => Int -> Text
pathOfPage number = cs (Wai.rawPathInfo ?request <> renderQuery True parameters)
  where
    parameters = filter (\(name, _) -> name /= "page") (Wai.queryString ?request) <> [("page", Just (cs (tshow number)))]
