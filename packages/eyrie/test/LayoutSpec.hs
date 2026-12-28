-- | 写しの中身の並べ方（設計書 6.2）。権限は、利用側が決める値で、大きさに上限がない。
module LayoutSpec (spec) where

import Data.ByteString (ByteString)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie
import Eyrie.Copy.Layout
import Eyrie.Name
import Eyrie.Record
import Eyrie.Sketch
import Eyrie.Testing.Scenario


-- | 端末や利用者の識別子を持つ権限の代わり。
type Named = ByteString


codec :: FastCodec Named ()
codec =
    FastCodec {
        codecVersion = "named/1"
        , packEvent = mempty
        , unpackEvent = const (Just ())
        , packPermission = Builder.byteString
        , unpackPermission = \bytes -> if "bad" `BS.isPrefixOf` bytes then Nothing else Just (BS.copy bytes)
        }


device :: Int -> Set Named
device n = Set.fromList ["write", BS.replicate 60 (fromIntegral n)]


drawnFrom :: [Lineage Named] -> Map.Map CommitId (Sketch Named ())
drawnFrom lineages =
    Map.fromList
        [ ( i
          , Sketch
                (Kept (fromMaybe (error "name") (mkName (BS.replicate 16 1))) Nothing mempty 0 mempty)
                (Just (Footprint i l))
                mempty
                []
                mempty
                Nothing
                Nothing
          )
        | (n, l) <- zip [1 ..] lineages
        , let
            i = sampleId n
        ]


spec :: Spec
spec = describe "写しの並べ方" do
    let
        founder' = Principal origin' 0
        origin' = sampleId 1
        known = Map.singleton "sample/1" id
        packed = packIndex codec mempty . drawnFrom
        reread = fmap (fmap outlined . drawn) . unpackIndex codec known
        writtenBy who n = Events (sampleId n) (Signed founder' mempty (Map.singleton founder' who)) mempty
        every =
            [ Root
                (Signed founder' mempty (Map.singleton founder' (device 1)))
                ( Map.fromList
                    [(0, Enrol (Enrolment (device 1) Nothing ItsSignature)), (1, EnrolForOneUse (device 2))]
                )
            , Events
                origin'
                (Signed founder' mempty (Map.fromList [(founder', device 2), (Principal origin' 1, Set.empty)]))
                ( Map.fromList
                    [ (0, Withdraw founder' (device 3))
                    , (1, Enrol (Enrolment (device 1) (Just founder') NoProof))
                    , (2, Enrol (Enrolment (device 1) Nothing ItsSignatureThroughout))
                    ]
                )
            , Resolution
                (Set.fromList [origin'])
                mempty
                (Signed founder' mempty (Map.singleton founder' (device 3)))
            ]

    it "FR-EYR-129 識別子を持つ権限を、登録・縮小・使った権限のどこに書いても、同じものを読む" $
        reread (packed every) `shouldBe` Just (fmap outlined (drawnFrom every))

    it "NFR-EYR-014 同じ権限の組は、一度だけ書く。記録が増えても、権限の分は増えない" do
        let
            size who n = BS.length (packed (map (writtenBy who) [1 .. n]))
            -- 権限のない記録との差が、権限の分になる
            costOf who n = size who n - size Set.empty n
        -- 組の中身と、記録ごとの番号
        costOf (device 1) 100 - costOf (device 1) 10 `shouldSatisfy` (<= 90)
        costOf (device 1) 100 `shouldSatisfy` (> 60)

    it "FR-EYR-129 利用側が読めない権限が一つでもあれば、写しを使わない" $
        reread (packed (writtenBy (Set.fromList ["bad"]) 1 : every)) `shouldBe` Nothing
