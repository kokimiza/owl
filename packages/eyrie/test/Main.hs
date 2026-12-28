module Main (main) where

import System.IO (hSetEncoding, stderr, stdout, utf8)
import Test.Hspec

import AdoptSpec qualified
import ArrivalSpec qualified
import CanonicalSpec qualified
import CommitFormatSpec qualified
import CopySpec qualified
import CosignerSpec qualified
import DevicesSpec qualified
import EndorsingSpec qualified
import EnvelopeSpec qualified
import ErasureSpec qualified
import ExampleSpec qualified
import ExchangeSpec qualified
import FleetSpec qualified
import ForeignSpec qualified
import HistorySpec qualified
import ImportSpec qualified
import ImpostorSpec qualified
import JoinSpec qualified
import JudgeSpec qualified
import KeySpec qualified
import LadderSpec qualified
import LayoutSpec qualified
import LingeringSpec qualified
import LongSpec qualified
import MixedSpec qualified
import NewcomerSpec qualified
import OneUseSpec qualified
import OrderSpec qualified
import PackSpec qualified
import RangeSpec qualified
import RecordSpec qualified
import RecoverySpec qualified
import ScopeSpec qualified
import ShareSpec qualified
import ShedSpec qualified
import ShedWitnessSpec qualified
import StoreSpec qualified
import StrangeSpec qualified
import TamperSpec qualified
import VectorSpec qualified
import WitnessSpec qualified


-- Windows のコンソール既定の文字コードに依存せず、日本語のテスト名を出力する
main :: IO ()
main = do
    hSetEncoding stdout utf8
    hSetEncoding stderr utf8
    hspec
        ( parallel
            ( HistorySpec.spec
                *> ExampleSpec.spec
                *> OneUseSpec.spec
                *> CosignerSpec.spec
                *> NewcomerSpec.spec
                *> KeySpec.spec
                *> JudgeSpec.spec
                *> EndorsingSpec.spec
                *> OrderSpec.spec
                *> CanonicalSpec.spec
                *> EnvelopeSpec.spec
                *> CommitFormatSpec.spec
                *> TamperSpec.spec
                *> WitnessSpec.spec
                *> VectorSpec.spec
                *> ExchangeSpec.spec
                *> StoreSpec.spec
                *> RecordSpec.spec
                *> RangeSpec.spec
                *> CopySpec.spec
                *> MixedSpec.spec
                *> ScopeSpec.spec
                *> ForeignSpec.spec
                *> StrangeSpec.spec
                *> ImportSpec.spec
                *> ImpostorSpec.spec
                *> ArrivalSpec.spec
                *> JoinSpec.spec
                *> AdoptSpec.spec
                *> LadderSpec.spec
                *> LayoutSpec.spec
                *> LongSpec.spec
                *> FleetSpec.spec
                *> ShareSpec.spec
                *> ShedSpec.spec
                *> ShedWitnessSpec.spec
                *> PackSpec.spec
                *> ErasureSpec.spec
                *> LingeringSpec.spec
                *> RecoverySpec.spec
                *> DevicesSpec.spec
            )
        )
