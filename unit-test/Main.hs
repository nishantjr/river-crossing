import           Test.Tasty

import qualified Crossing.Layout.I3Test as I3
import qualified Crossing.Layout.ChooseTest as Choose

main :: IO ()
main = defaultMain $ testGroup "Layout" [I3.testTree, Choose.testTree]
