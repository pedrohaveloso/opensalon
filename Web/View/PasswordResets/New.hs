module Web.View.PasswordResets.New where

import Web.View.Component.Account
import Web.View.Prelude

data NewView = NewView

instance View NewView where
  beforeRender _ = setTitle "Nova senha"

  html NewView =
    accountPage
      "Criar uma nova senha"
      [hsx|
        <form method="POST" action={CreatePasswordResetAction} class="grid gap-4">
          <div>
            <label for="email" class="field-label">E-mail</label>
            <input id="email" name="email" type="email" class="input w-full" autocomplete="email" required="required"/>
          </div>

          <div><button type="submit" class="btn btn-primary">Enviar link</button></div>
        </form>
      |]
