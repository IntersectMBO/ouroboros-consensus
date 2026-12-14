from pathlib import Path
import argparse

parser = argparse.ArgumentParser(description="Regenerate the two policy copies from this checkout")
parser.add_argument('--check', action='store_true', help="verify without writing")
args = parser.parse_args()

def write(path, text):
    if args.check:
        if path.read_text() != text:
            raise SystemExit(f"stale policy copy: {path}")
    else:
        path.write_text(text)


directory = Path(__file__).resolve().parent
repo = directory.parent.parent.parent
source = (repo / 'ouroboros-consensus/src/ouroboros-consensus/Ouroboros/Consensus/MiniProtocol/LeiosFetch/Decision.hs').read_text()
start = source.index('import Cardano.Slotting.Slot')
imports = source[start:source.index('{-------------------------------------------------------------------------------', start)]
tail = source[source.index('-- | A refusal can stop one kind of assignment'):]
header = '''{-# LANGUAGE DataKinds #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -ffull-laziness -fcse #-}
module MODULE (assignRequestsObserved, ClosureOfferTimes, orderedClosureSources) where
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Decision hiding
  (assignRequestsObserved, ClosureOfferTimes, orderedClosureSources)
'''
root = directory / 'Prototype'
write(root / 'Original.hs', header.replace('MODULE', 'Prototype.Original') + imports + tail)

assert tail.count('Map.lookup peer times >>= Map.lookup point') == 2
optimized = tail.replace('Map.lookup peer times >>= Map.lookup point', 'times peer point')
optimized = optimized.replace('type ClosureOfferTimes peer = Map peer (Map LeiosPoint Time)',
                              'type ClosureOfferTimes peer = peer -> LeiosPoint -> Maybe Time')
optimized = optimized.replace('  R.Runtime m peer ->\n  Time ->', '  Bool ->\n  R.Runtime m peer ->\n  Time ->', 1)
optimized = optimized.replace('assignRequestsObserved rt now forecast horizon times offers outstanding = do',
                              'assignRequestsObserved filterCompleted rt now forecast horizon times offers outstanding = do')
optimized = optimized.replace('(orderedOffers horizon (ebState outstanding))',
                              '(orderedOffers horizon filterCompleted (ebState outstanding))')
optimized = optimized.replace('orderedOffers :: Maybe (SlotNo, Word64) -> Map.Map LeiosPoint v -> [(LeiosPoint, v)]',
                              'orderedOffers :: Maybe (SlotNo, Word64) -> Bool -> Map.Map LeiosPoint EbState -> [(LeiosPoint, EbState)]')
optimized = optimized.replace('orderedOffers horizon offers = high ++ low',
                              'orderedOffers horizon filterCompleted offers = high ++ low')
optimized = optimized.replace('[(pointSlotNo point, (point, offer)) | (point, offer) <- Map.toAscList offers]',
                              '[(pointSlotNo point, (point, offer)) | (point, offer) <- Map.toAscList offers, not filterCompleted || needsFetch offer]')
optimized += '''
-- A temporary planning view. Retain the complete outstanding state itself.
needsFetch :: EbState -> Bool
needsFetch (MkEbState _ state) = case state of
  NoBody -> True
  BodyAcquired pool -> not (Jobs.nullJobPool pool)
  ReceivingFromForge{} -> False
'''
optimized = optimized.replace('ClosureOfferTimes', 'ClosureOfferTimeLookup')
opt_header = header.replace('MODULE', 'Prototype.Optimized').replace(
    '(assignRequestsObserved, ClosureOfferTimes, orderedClosureSources)',
    '(assignRequestsObserved, ClosureOfferTimeLookup, orderedClosureSources)')
write(root / 'Optimized.hs', opt_header + imports + optimized)
