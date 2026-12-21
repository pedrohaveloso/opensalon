module Web.View.Component.ServiceForm where

import Web.View.Prelude

renderServiceForm :: Text -> Text -> Service -> Html
renderServiceForm path submitLabel service =
  formFor'
    service
    path
    [hsx|
      <div class="panel grid gap-4">
        {nameField}
        {descriptionField}

        <div class="grid gap-4 sm:grid-cols-3">
          {priceField}
          {durationField}
          {quantityField}
        </div>

        {statusField}
        <div>{submitButton {label = submitText}}</div>
      </div>
    |]
  where
    submitText = [hsx|{submitLabel}|]

    nameField :: (?formContext :: FormContext Service) => FormField
    nameField =
      (textField #name)
        { fieldLabel = "Nome",
          required = True,
          additionalAttributes = [("maxlength", tshow maximumNameLength)]
        }

    descriptionField :: (?formContext :: FormContext Service) => FormField
    descriptionField =
      (textareaField #description)
        { fieldLabel = "Descrição",
          additionalAttributes = [("rows", "4"), ("maxlength", tshow maximumServiceDescriptionLength)]
        }

    priceField :: (?formContext :: FormContext Service) => FormField
    priceField =
      (textField #priceInCents)
        { fieldLabel = "Preço (R$)",
          fieldValue = formatPriceInput service.priceInCents,
          required = True,
          additionalAttributes = [("inputmode", "decimal")]
        }

    durationField :: (?formContext :: FormContext Service) => FormField
    durationField =
      (numberField #durationInMinutes)
        { fieldLabel = "Duração (minutos)",
          required = True,
          additionalAttributes = [("min", "1"), ("max", tshow maximumDurationInMinutes)]
        }

    quantityField :: (?formContext :: FormContext Service) => FormField
    quantityField =
      (numberField #quantity)
        { fieldLabel = "Quantidade (opcional)",
          additionalAttributes = [("min", "0"), ("max", tshow maximumQuantity)]
        }

    statusField :: (?formContext :: FormContext Service) => FormField
    statusField =
      (selectField #status statusOptions)
        { fieldLabel = "Situação",
          placeholder = "Escolha a situação"
        }

    statusOptions = allEnumValues @ServiceStatus

instance CanSelect ServiceStatus where
  type SelectValue ServiceStatus = ServiceStatus
  selectValue status = status
  selectLabel = \case
    Active -> "Ativo (aparece no site e pode ser agendado)"
    Unavailable -> "Indisponível (aparece no site, sem agendamento)"
    Inactive -> "Inativo (não aparece no site)"
