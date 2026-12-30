import Data.Text qualified as T

main :: IO ()
main = do
  let report = T.pack "scale 0.1369863013698631 metres; cleaned mesh /tmp/x/clean.ply"
  -- direct application (NOT a section): report forces "scale " to Text
  putStrLn ("directApp    = " ++ show (T.isInfixOf "scale " report))
  putStrLn ("prefixOf     = " ++ show (T.isPrefixOf "scale " report))
  putStrLn ("infixMetres  = " ++ show (T.isInfixOf "metres" report))
