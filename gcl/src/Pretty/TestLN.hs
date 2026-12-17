-- ChAoS(Pretty): Delete this test file once fully integrated.
module Pretty.TestLN (prettyFile) where

import Control.Monad.Except (runExcept)
import Control.Monad.Reader (runReaderT)
import Control.Monad.State (evalStateT)
import qualified Data.Text.IO as Text
import Pretty.AbstractLN ()
import Pretty.Util (toText)
import qualified Syntax.Concrete.Instances.ToAbstractLN as LN
import qualified Syntax.Parser as Parser

prettyFile :: FilePath -> IO ()
prettyFile path = do
  source <- Text.readFile path
  case Parser.scanAndParse Parser.program path source of
    Left err -> print err
    Right concrete ->
      case runExcept (evalStateT (runReaderT (LN.toAbstract concrete) ([], [], [], False, [])) 0) of
        Left err -> print err
        Right program -> Text.putStrLn (toText program)
