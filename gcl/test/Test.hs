import System.IO (hSetEncoding, stderr, stdin, stdout, utf8)
import qualified Test.Config as Config
import qualified Test.Dig as Dig
import qualified Test.Move as Move
import qualified Test.OrigCoord as OrigCoord
import qualified Test.Parser as Parser
import qualified Test.Reduce2 as Reduce2
import qualified Test.Reduce3 as Reduce3
import qualified Test.Reduce4 as Reduce4
import qualified Test.Render as Render
import qualified Test.SMT as SMT
import qualified Test.ServerLineEndings as ServerLineEndings
import qualified Test.ServerReduce as ServerReduce
import qualified Test.ServerRefine as ServerRefine
import qualified Test.ServerUpdate as ServerUpdate
import qualified Test.SrcLoc as SrcLoc
import qualified Test.Subst2 as Subst2
import qualified Test.Subst2Property as Subst2Property
import Test.Tasty
  ( TestTree,
    defaultMain,
    testGroup,
  )
import qualified Test.ToAbstractLN as ToAbstractLN
import qualified Test.Type as Type

main :: IO ()
main = do
  hSetEncoding stdin utf8
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  defaultMain tests

-- TODO: un-un-comment other tests, after fixing parse errors
tests :: TestTree
tests =
  testGroup
    "Tests"
    [ Config.tests,
      Dig.tests,
      Move.tests,
      OrigCoord.tests,
      Parser.tests,
      Reduce2.tests,
      Reduce3.tests,
      Reduce4.tests,
      Render.tests,
      SMT.tests,
      ServerLineEndings.tests,
      ServerReduce.tests,
      ServerRefine.tests,
      ServerUpdate.tests,
      SrcLoc.tests,
      Subst2.tests,
      Subst2Property.tests,
      ToAbstractLN.tests,
      Type.tests
    ]
