import           Test.Tasty

import qualified Crossing.Layout.I3Test as I3

main :: IO ()
main = defaultMain $ I3.testTree
