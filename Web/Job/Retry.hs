module Web.Job.Retry where

import IHP.Job.Types (BackoffStrategy (..))
import IHP.Prelude

mailBackoff :: BackoffStrategy
mailBackoff = ExponentialBackoff {delayInSeconds = 30}

mailTimeoutInMicroseconds :: Maybe Int
mailTimeoutInMicroseconds = Just (60 * 1000000)
