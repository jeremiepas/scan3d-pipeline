import Data.Text qualified as T

main :: IO ()
main = do
  let report = T.pack "scale 0.1369863013698631 metres; cleaned mesh /tmp/x/clean.ply"
  -- mirror of the test's line 186:  report shouldSatisfy (`T.isInfixOf` "scale ")
  let pred186 = (`T.isInfixOf` "scale ")
  putStrLn ("pred186 report = " ++ show (pred186 report))
  -- mirror of the test's line 188:  report shouldSatisfy ((path) `T.isInfixOf`)
  let path = T.pack "/tmp/x/clean.ply"
      pred188 = (path `T.isInfixOf`)
  putStrLn ("pred188 report = " ++ show (pred188 report))
  -- mirror of the test's line 187
  let pred187 = (`T.isInfixOf` "metres")
  putStrLn ("187 report   = " ++ show (pred187 report))
