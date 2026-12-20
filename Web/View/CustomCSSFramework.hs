module Web.View.CustomCSSFramework (customTailwind) where

import IHP.HSX.Markup (Html)
import IHP.HSX.MarkupQQ (hsx)
import IHP.Prelude
import IHP.View.CSSFramework.Unstyled (unstyled)
import IHP.View.Types
import Network.Wai.Middleware.FlashMessages (FlashMessage (..))

customTailwind :: CSSFramework
customTailwind =
  unstyled
    { styledFlashMessage = \_ flashMessage -> renderFlashMessage flashMessage,
      styledLabelClass = "field-label",
      styledInputClass = \_ formField -> inputClassFor formField.fieldType,
      styledInputInvalidClass = \_ _ -> "border-error-content",
      styledFormFieldHelp = \_ formField -> renderHelp formField.helpText,
      styledValidationResultClass = "mt-1.5 w-fit rounded-selector bg-error px-2 py-1 text-sm font-medium text-error-content",
      styledSubmitButtonClass = "btn btn-primary"
    }

renderFlashMessage :: FlashMessage -> Html
renderFlashMessage = \case
  SuccessFlashMessage message -> [hsx|<div class="alert alert-success mb-4" role="status">{message}</div>|]
  ErrorFlashMessage message -> [hsx|<div class="alert alert-error mb-4" role="alert">{message}</div>|]

inputClassFor :: InputType -> Text
inputClassFor = \case
  TextareaInput -> "textarea w-full"
  SelectInput {} -> "select w-full"
  FileInput -> "file-input w-full"
  CheckboxInput -> "checkbox checkbox-primary"
  _ -> "input w-full"

renderHelp :: Text -> Html
renderHelp helpText = unless (helpText == "") [hsx|<p class="muted mt-1.5 text-sm">{helpText}</p>|]
