module Node.Z.SSBM.Slp.ID where

import Node.Z.Prelude

import Z.SSBM.Slp.Read.Impl as SlpRead
import Z.Z.Opt as O

xRun :: forall x. Array String -> E' JsError x @@@^-> Unit
xRun args = do
  x'argParse "slp-id" cliInfo args \(CliOpts opts) -> do
    buffer <- x'readFile opts.filename
    parsed <- unwrap !$! SlpRead.xParse buffer
    x'out $ ident'key parsed

newtype CliOpts = CliOpts { filename :: String }

cliOpts :: O.Parser CliOpts
cliOpts = map CliOpts $ (\filename -> { filename }) <$> O.strArgument
  (O.metavar "SLP_FILE" <> O.help ".slp file to get the id of")

cliInfo :: O.ParserInfo CliOpts
cliInfo = O.info (cliOpts O.<**> O.helper) O.fullDesc
