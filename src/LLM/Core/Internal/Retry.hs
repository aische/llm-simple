-- | The retry loop behind 'LLM.Core.Utils.withRetry', with the choice of
-- which errors to retry.
module LLM.Core.Internal.Retry
  ( withRetryWhen,
  )
where

import Control.Retry (RetryPolicyM, RetryStatus (rsIterNumber), retrying)
import Data.Text (Text)
import Data.Text qualified as T
import LLM.Core.Types (LLMError, LLMResult)

-- | Retry an action with the policy while it fails with an error the
-- predicate accepts. Logs each retried error through @logRetryableError@.
withRetryWhen ::
  (LLMError -> Bool) ->
  RetryPolicyM IO ->
  (Text -> IO ()) ->
  IO (LLMResult a) ->
  IO (LLMResult a)
withRetryWhen retryable policy logRetryableError action =
  retrying
    policy
    ( \status result -> case result of
        Left err | retryable err -> do
          logRetryableError $
            "Retryable error (attempt "
              <> T.pack (show (rsIterNumber status + 1))
              <> "): "
              <> T.pack (show err)
          pure True
        _ -> pure False
    )
    (const action)
