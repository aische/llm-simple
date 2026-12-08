module LLM.Tools.CopyFile (copyFileToolTyped, CopyFileToolArgs (..)) where

import Autodocodec qualified as AC
import Data.Aeson (FromJSON)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import LLM.Core.Types (TypedTool (..))
import LLM.Tools.FsConfig (FsConfig, sandboxPath, sandboxSymlink, sandboxWritePath, withWorkspacePaths)
import LLM.Tools.Internal.PathLock (withPathLock)
import System.Directory (copyFile, doesDirectoryExist, doesFileExist, doesPathExist)

data CopyFileToolArgs = CopyFileToolArgs
  { _cfSrc :: Text,
    _cfDst :: Text
  }
  deriving (Generic)
  deriving (FromJSON) via (AC.Autodocodec CopyFileToolArgs)

instance AC.HasCodec CopyFileToolArgs where
  codec =
    AC.object "copy source to destination" $
      CopyFileToolArgs
        <$> AC.requiredField "source" "Relative path of the file to copy" AC..= (._cfSrc)
        <*> AC.requiredField "destination" "Relative destination path (including filename)" AC..= (._cfDst)

copyFileToolTyped :: FsConfig -> TypedTool ctx CopyFileToolArgs
copyFileToolTyped cfg =
  TypedTool
    { ttoolName = "copy_file",
      ttoolDescription =
        "Copy a file from source to destination (both paths relative to the workspace). "
          <> "Overwrites the destination if it already exists. "
          <> "Creates parent directories at the destination as needed.",
      ttoolReadonly = False,
      ttoolExecute = const (withWorkspacePaths cfg . copyFileExecTyped cfg)
    }

copyFileExecTyped :: FsConfig -> CopyFileToolArgs -> IO Text
copyFileExecTyped cfg args = do
  let src = args._cfSrc
      dst = args._cfDst
  -- Refuse symbolic-link sources: copying would either dereference the
  -- link (potentially pulling content from outside the sandbox) or be
  -- ambiguous about whether the link itself should be reproduced.
  -- Checked before resolving, since `sandboxPath` follows the link.
  srcLink <- sandboxSymlink cfg (T.unpack src)
  if isJust srcLink
    then pure $ "Error: refusing to copy symbolic link source: " <> src
    else do
      srcResolved <- sandboxPath cfg (T.unpack src)
      srcExists <- doesPathExist srcResolved
      if not srcExists
        then pure $ "Error: source does not exist: " <> src
        else do
          srcIsFile <- doesFileExist srcResolved
          srcIsDir <- doesDirectoryExist srcResolved
          case (srcIsFile, srcIsDir) of
            (False, True) -> pure $ "Error: source is a directory, not a regular file: " <> src
            (False, False) -> pure $ "Error: source is not a regular file: " <> src
            _ -> do
              dstResolved <- sandboxWritePath cfg (T.unpack dst)
              -- The same lock as the other tools that write a file, so a
              -- concurrent edit of the destination is not lost. Only the
              -- destination: the lock is not reentrant, and the source may
              -- be the same file.
              withPathLock dstResolved $ copyFile srcResolved dstResolved
              pure $ "Successfully copied " <> src <> " to " <> dst
