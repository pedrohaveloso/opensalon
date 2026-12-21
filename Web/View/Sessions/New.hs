module Web.View.Sessions.New where

import Web.View.Component.Account
import Web.View.Prelude

newtype NewView = NewView {email :: Text}

instance View NewView where
  beforeRender _ = setTitle "Entrar"

  html NewView {email} =
    accountPage
      "Entrar"
      [hsx|
        <form method="POST" action={CreateSessionAction} class="grid gap-4 md:grid-cols-2">
          <div>
            <label for="email" class="field-label">E-mail</label>
            <input id="email" name="email" type="email" value={email} class="input w-full" autocomplete="email" required="required"/>
          </div>

          <div>
            <label for="password" class="field-label">Senha</label>
            <input id="password" name="password" type="password" class="input w-full" autocomplete="current-password" required="required"/>
          </div>

          <div class="md:col-span-2"><button type="submit" class="btn btn-primary">Entrar</button></div>
        </form>

        <div class="mt-6 flex flex-wrap justify-between gap-3">
          <a href={NewRegistrationAction} class="text-link">Criar conta</a>
          <a href={NewPasswordResetAction} class="text-link">Esqueci minha senha</a>
        </div>
      |]
