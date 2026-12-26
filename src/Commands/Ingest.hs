module Commands.Ingest where

import Logic.Ingest as Ing
import qualified Options.Runtime as Rto

ingestCmd :: FilePath -> FilePath -> Rto.RunOptions -> IO ()
ingestCmd source target rtOpts = do
  putStrLn "@[ingestCmd] starting."
  Ing.process source target
