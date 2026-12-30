-- | Tests of mesh cleaning: the plan, and the runner against a stub mesh tool.
module Scan3D.MeshSpec (spec) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.List (group, sort)
import Data.Text qualified as T
import Scan3D.Mesh
import System.Directory
  ( createDirectoryIfMissing, getPermissions, getTemporaryDirectory, removePathForcibly
  , setOwnerExecutable, setPermissions
  )
import System.Environment (getEnv, setEnv)
import System.Process (getCurrentPid)
import Test.Hspec

-- | The triangles of an ASCII PLY file.
readFaces :: FilePath -> IO [[Int]]
readFaces file = do
  ls <- lines <$> readFile file
  let body = drop 1 (dropWhile (/= "end_header") ls)
      nv = sum [read n | ["element", "vertex", n] <- map words ls] :: Int
  pure [map read (drop 1 ws) | l <- drop nv body, let ws = words l, take 1 ws == ["3"]]

-- | Watertight: every undirected edge belongs to exactly two faces.
watertight :: [[Int]] -> Bool
watertight fs = all ((== 2) . length) (group (sort [(min a b, max a b) | (a, b) <- directedEdges fs]))

-- | The directed edges of the faces.
directedEdges :: [[Int]] -> [(Int, Int)]
directedEdges fs = concat [zip f (drop 1 f ++ take 1 f) | f <- fs]

-- | Consistent winding: every directed edge appears exactly once.
consistentWinding :: [[Int]] -> Bool
consistentWinding fs = all ((== 1) . length) (group (sort (directedEdges fs)))

-- | Run an action with a stub @scan3d-mesh.py@ first on @PATH@. It logs its argv, one line per
-- call, and writes a fixed output: a tetrahedron with one face flipped for @decimate@, a
-- consistently wound one with a face missing for @orient@, the closed tetrahedron for @close@. Receives the work directory and the log file.
withStub :: (FilePath -> FilePath -> IO a) -> IO a
withStub act = bracket setup teardown $ \(_, root) -> act (root ++ "/work") (root ++ "/log")
  where
    setup = do
      tmp <- getTemporaryDirectory
      pid <- getCurrentPid
      let root = tmp ++ "/scan3d-mesh-spec-" ++ show pid
          bin = root ++ "/bin"
          stub = bin ++ "/scan3d-mesh.py"
          base = ["3 0 2 1", "3 0 1 3", "3 1 2 3"]
          tetra faces =
            [ "ply", "format ascii 1.0", "element vertex 4"
            , "property float x", "property float y", "property float z"
            , "element face " ++ show (length faces), "property list uchar int vertex_indices", "end_header"
            , "0 0 0", "1 0 0", "0 1 0", "0 0 1"
            ]
              ++ faces
          writeOut name faces =
            [ "  " ++ name ++ ")"
            , "    cat > \"$out\" <<'EOF'"
            ]
              ++ tetra faces
              ++ ["EOF"
                 , "    ;;"]
      removePathForcibly root
      createDirectoryIfMissing True bin
      createDirectoryIfMissing True (root ++ "/work")
      writeFile (root ++ "/log") ""
      writeFile stub . unlines $
        [ "#!/bin/sh"
        , "echo \"$*\" >> " ++ root ++ "/log"
        , "for a; do out=$a; done"
        , "case \"$1\" in"
        ]
          ++ writeOut "decimate" (base ++ ["3 0 2 3"])
          ++ writeOut "orient" base
          ++ writeOut "close" (base ++ ["3 0 3 2"])
          ++ ["esac", "exit 0"]
      getPermissions stub >>= setPermissions stub . setOwnerExecutable True
      oldPath <- getEnv "PATH"
      setEnv "PATH" (bin ++ ":" ++ oldPath)
      pure (oldPath, root)
    teardown (oldPath, root) = setEnv "PATH" oldPath >> removePathForcibly root

-- | A plan that must be accepted.
planOf :: Int -> FilePath -> FilePath -> IO [Step]
planOf n s t = either (\e -> expectationFailure (T.unpack e) >> pure []) pure (cleaningPlan n 30 s t)

fixture :: FilePath
fixture = "test/fixtures/cube-hole.ply"

-- | The whole spec.
spec :: Spec
spec = planSpec >> runSpec >> edgeSpec

-- | The pure checks, on the input fixture.
edgeSpec :: Spec
edgeSpec = describe "winding check" $ do
  it "fails on the fixture: a flipped face" $ do
    fs <- readFaces fixture
    length fs `shouldBe` 11
    consistentWinding fs `shouldBe` False
    watertight fs `shouldBe` False
  it "holds on a cube with outward faces" $ do
    let cube =
          [ [0, 2, 1], [0, 3, 2], [4, 5, 6], [4, 6, 7], [0, 1, 5], [0, 5, 4]
          , [3, 7, 6], [3, 6, 2], [0, 4, 7], [0, 7, 3], [1, 2, 6], [1, 6, 5] ]
    consistentWinding cube `shouldBe` True
    watertight cube `shouldBe` True
    watertight (drop 1 cube) `shouldBe` False
    consistentWinding (map reverse (take 1 cube) ++ drop 1 cube) `shouldBe` False

-- | The matrix of 'cleaningPlan'.
planSpec :: Spec
planSpec = describe "cleaningPlan" $ do
  it "decimates, orients then closes, chaining the outputs from the source to the target" $
    cleaningPlan 500 30 "/w/mesh.ply" "/w/clean.ply"
      `shouldBe` Right
        [ Step (Decimate 500) "/w/mesh.ply" "/w/clean.decimated.ply"
        , Step Orient "/w/clean.decimated.ply" "/w/clean.oriented.ply"
        , Step (Close 30) "/w/clean.oriented.ply" "/w/clean.ply"
        ]
  it "works for a source and a target in different directories and for paths with spaces" $
    forM_ [("/a/mesh.ply", "/b/clean.ply"), ("/my dir/mesh.ply", "/my dir/out/clean mesh.ply")] $ \(s, t) -> do
      steps <- planOf 10 s t
      map stepInput (take 1 steps) `shouldBe` [s]
      map stepOutput (drop (length steps - 1) steps) `shouldBe` [t]
      map stepInput (drop 1 steps) `shouldBe` map stepOutput (init steps)
      map stepOutput steps `shouldNotContain` [s]
  it "refuses a source equal to the target" $
    cleaningPlan 10 30 "/w/m.ply" "/w/m.ply" `shouldSatisfy` either (const True) (const False)
  it "refuses a face target below 1" $
    cleaningPlan 0 30 "/w/m.ply" "/w/c.ply" `shouldSatisfy` either (const True) (const False)
  it "refuses a hole size below 1" $
    cleaningPlan 10 0 "/w/m.ply" "/w/c.ply" `shouldSatisfy` either (const True) (const False)
  it "builds argument vectors with targetfacenum, run without a shell" $ do
    steps <- planOf 500 "/w/m.ply" "/w/c.ply"
    map stepArgv steps
      `shouldBe` [ ["scan3d-mesh.py", "decimate", "--targetfacenum", "500", "/w/m.ply", "/w/c.decimated.ply"]
                 , ["scan3d-mesh.py", "orient", "/w/c.decimated.ply", "/w/c.oriented.ply"]
                 , ["scan3d-mesh.py", "close", "--maxholesize", "30", "/w/c.oriented.ply", "/w/c.ply"]
                 ]

-- | The scenario "A mesh is decimated and closed", for the decimate and orient steps, against a stub.
runSpec :: Spec
runSpec = describe "runSteps" $ do
  it "decimates, orients and closes: fewer faces, consistent winding, watertight" $
    withStub $ \work logf -> do
      let target = work ++ "/clean.ply"
      steps <- planOf 4 fixture target
      runSteps steps `shouldReturn` Right ()
      logged <- map words . lines <$> readFile logf
      map (take 1) logged `shouldBe` [["decimate"], ["orient"], ["close"]]
      logged !! 2 `shouldSatisfy` (\ws -> "--maxholesize" `elem` ws && "30" `elem` ws)
      logged !! 0 `shouldSatisfy` (\ws -> "--targetfacenum" `elem` ws && "4" `elem` ws)
      input <- readFaces fixture
      mid <- readFaces (work ++ "/clean.decimated.ply")
      oriented <- readFaces (work ++ "/clean.oriented.ply")
      out <- readFaces target
      length mid `shouldSatisfy` (< length input)
      length out `shouldSatisfy` (< length input)
      consistentWinding mid `shouldBe` False
      consistentWinding oriented `shouldBe` True
      watertight oriented `shouldBe` False
      consistentWinding out `shouldBe` True
      watertight out `shouldBe` True
  it "reports the step that fails" $
    withStub $ \work _ -> do
      setEnv "PATH" "/nonexistent"
      steps <- planOf 4 fixture (work ++ "/c.ply")
      r <- runSteps steps
      r `shouldSatisfy` either (T.isInfixOf "decimate") (const False)
