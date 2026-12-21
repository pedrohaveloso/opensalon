module Web.View.Component.ProfessionalForm where

import Web.View.Prelude

renderServiceChoices :: [Service] -> [Id Service] -> Html
renderServiceChoices services chosenServiceIds =
  [hsx|
    <fieldset>
      <legend class="field-label">Serviços que faz</legend>
      {if null services then noServices else serviceChoices}
    </fieldset>
  |]
  where
    noServices = [hsx|<p class="muted">Cadastre os serviços do salão primeiro.</p>|]
    serviceChoices = [hsx|<div class="grid gap-2 sm:grid-cols-2">{forEach services renderChoice}</div>|]

    renderChoice service =
      [hsx|
        <label class="choice">
          <input
            type="checkbox"
            name="serviceIds"
            value={tshow service.id}
            checked={service.id `elem` chosenServiceIds}
            class="checkbox checkbox-primary"
          />
          {service.name}
        </label>
      |]
