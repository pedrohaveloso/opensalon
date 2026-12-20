module Web.View.Component.Account where

import Web.View.Prelude

accountPage :: Text -> Html -> Html
accountPage title content =
  [hsx|
    {pageHeader title mempty}
    <div class="panel">{content}</div>
  |]

contactFields :: (?formContext :: FormContext User) => Bool -> Html -> Html
contactFields isEmailRequired additionalField =
  [hsx|
    <div class="grid items-start gap-4 md:grid-cols-2">
      {nameField}
      {phoneField}
      {contactEmailField}
      {additionalField}
    </div>
  |]
  where
    nameField =
      (textField #name)
        { fieldLabel = "Nome",
          required = True,
          additionalAttributes = [("autocomplete", "name"), ("maxlength", tshow maximumNameLength)]
        }

    phoneField =
      (maskedPhone (textField #phone))
        { placeholder = "(14) 99111-1111",
          additionalAttributes = ("autocomplete", "tel") : phoneAttributes
        }

    contactEmailField =
      (emailField #email)
        { fieldLabel = if isEmailRequired then "E-mail" else "E-mail (opcional)",
          required = isEmailRequired,
          additionalAttributes = [("autocomplete", "email"), ("maxlength", tshow maximumEmailLength)]
        }

maskedPhone :: FormField -> FormField
maskedPhone field =
  field
    { fieldLabel = "Telefone com DDD",
      fieldValue = formatPhone field.fieldValue,
      required = True,
      additionalAttributes = phoneAttributes
    }

phoneAttributes :: [(Text, Text)]
phoneAttributes = [("inputmode", "tel"), ("maxlength", "20"), ("data-phone", "true")]

passwordInput :: Text -> Bool -> Maybe Text -> Html
passwordInput label isRequired errorMessage =
  [hsx|
    <div>
      <label for="password" class="field-label">{label}</label>
      <input
        id="password"
        name="password"
        type="password"
        class="input w-full"
        autocomplete="new-password"
        minlength={tshow minimumPasswordLength}
        maxlength={tshow maximumPasswordLength}
        required={isRequired}
      />
      <p class="muted mt-1.5 text-sm">Use pelo menos {minimumPasswordLength} caracteres.</p>
      {forEach errorMessage renderError}
    </div>
  |]
  where
    renderError message =
      [hsx|<p class="mt-1.5 w-fit rounded-selector bg-error px-2 py-1 text-sm font-medium text-error-content">{message}</p>|]

passwordErrorOf :: User -> Maybe Text
passwordErrorOf = getValidationFailure #passwordHash
