module Structure
  ( HS,
    emptyHS,
    addElement,
    deleteElement,
    memberHS,
    filterHS,
    foldlHS,
    foldrHS,
    mapHS,
    mergeHS,
  )
where

import Data.Hashable (Hashable, hash)


defaultBucketCount :: Int
defaultBucketCount = 16

data Bucket a = BNil | BCons !a !(Bucket a) deriving (Show)

data Buckets a = BucketsNil | BucketsCons !(Bucket a) !(Buckets a) deriving (Show)

data HS a = HS
  { bucketCount :: !Int,
    size :: !Int,
    buckets :: !(Buckets a)
  }
  deriving (Show)

findIndex :: (Hashable a) => a -> Int -> Int
findIndex x dim = hash x `mod` dim

emptyHS :: Int -> HS a
emptyHS n =
  let count = if n <= 0 then defaultBucketCount else n
   in HS
        { bucketCount = count,
          size = 0,
          buckets = replicateBuckets count
        }

addElement :: (Hashable a) => a -> HS a -> HS a
addElement x hs = normalizeHS (insertInternal True x hs)

deleteElement :: (Hashable a) => a -> HS a -> HS a
deleteElement x hs = normalizeHS (deleteInternal True x hs)

memberHS :: (Hashable a) => a -> HS a -> Bool
memberHS x hs = bucketMember x (lookupBucket (findIndex x (bucketCount hs)) (buckets hs))

filterHS :: (Hashable a) => (a -> Bool) -> HS a -> HS a
filterHS p hs =
  let (buckets', newSize) = filterBuckets p (buckets hs)
      updated = hs {buckets = buckets', size = newSize}
   in normalizeHS updated

foldlHS :: (b -> a -> b) -> b -> HS a -> b
foldlHS f z hs = foldlBuckets f z (buckets hs)

foldrHS :: (a -> b -> b) -> b -> HS a -> b
foldrHS f z hs = foldrBuckets f z (buckets hs)

mapHS :: (Hashable b) => (a -> b) -> HS a -> HS b
mapHS f hs = normalizeHS (mapBuckets f (buckets hs) (emptyHS (bucketCount hs)))

-- Internal -----------------------------------------------------------------

mapBuckets :: (Hashable b) => (a -> b) -> Buckets a -> HS b -> HS b
mapBuckets _ BucketsNil acc = acc
mapBuckets f (BucketsCons bucket rest) acc =
  let acc' = mapBucket f bucket acc
   in mapBuckets f rest acc'

mapBucket :: (Hashable b) => (a -> b) -> Bucket a -> HS b -> HS b
mapBucket _ BNil acc = acc
mapBucket f (BCons bucketHead bucketTail) acc =
  let acc' = insertInternal True (f bucketHead) acc
   in mapBucket f bucketTail acc'

replicateBuckets :: Int -> Buckets a
replicateBuckets m
  | m <= 0 = BucketsNil
  | otherwise = BucketsCons BNil (replicateBuckets (m - 1))

deleteInternal :: (Hashable a) => Bool -> a -> HS a -> HS a
deleteInternal allowResize x hs =
  let idx = findIndex x (bucketCount hs)
      (buckets', deleted) = deleteAt idx x (buckets hs)
      size' = if deleted then max 0 (size hs - 1) else size hs
      updated = hs {buckets = buckets', size = size'}
   in if allowResize then ensureCapacity updated else updated

deleteAt :: (Eq a) => Int -> a -> Buckets a -> (Buckets a, Bool)
deleteAt _ _ BucketsNil = (BucketsNil, False)
deleteAt idx x (BucketsCons bucket rest)
  | idx <= 0 =
      let (bucket', deleted) = deleteFromBucket x bucket
       in (BucketsCons bucket' rest, deleted)
  | otherwise =
      let (rest', deleted) = deleteAt (idx - 1) x rest
       in (BucketsCons bucket rest', deleted)

deleteFromBucket :: (Eq a) => a -> Bucket a -> (Bucket a, Bool)
deleteFromBucket _ BNil = (BNil, False)
deleteFromBucket x (BCons y ys)
  | x == y = (ys, True)
  | otherwise =
      let (ys', deleted) = deleteFromBucket x ys
       in (BCons y ys', deleted)

filterBuckets :: (a -> Bool) -> Buckets a -> (Buckets a, Int)
filterBuckets _ BucketsNil = (BucketsNil, 0)
filterBuckets p (BucketsCons bucket rest) =
  let (bucket', keptInBucket) = filterBucket p bucket
      (rest', keptInRest) = filterBuckets p rest
   in (BucketsCons bucket' rest', keptInBucket + keptInRest)

filterBucket :: (a -> Bool) -> Bucket a -> (Bucket a, Int)
filterBucket _ BNil = (BNil, 0)
filterBucket p (BCons y ys)
  | p y =
      let (ys', count) = filterBucket p ys
       in (BCons y ys', count + 1)
  | otherwise = filterBucket p ys

lookupBucket :: Int -> Buckets a -> Bucket a
lookupBucket _ BucketsNil = BNil
lookupBucket idx (BucketsCons bucket rest)
  | idx <= 0 = bucket
  | otherwise = lookupBucket (idx - 1) rest

foldlBuckets :: (b -> a -> b) -> b -> Buckets a -> b
foldlBuckets _ acc BucketsNil = acc
foldlBuckets f acc (BucketsCons bucket rest) =
  let acc' = foldlBucket f acc bucket
   in foldlBuckets f acc' rest

foldlBucket :: (b -> a -> b) -> b -> Bucket a -> b
foldlBucket _ acc BNil = acc
foldlBucket f acc (BCons y ys) =
  let acc' = f acc y
   in foldlBucket f acc' ys

foldrBuckets :: (a -> b -> b) -> b -> Buckets a -> b
foldrBuckets _ acc BucketsNil = acc
foldrBuckets f acc (BucketsCons bucket rest) =
  let accRest = foldrBuckets f acc rest
   in foldrBucket f accRest bucket

foldrBucket :: (a -> b -> b) -> b -> Bucket a -> b
foldrBucket _ acc BNil = acc
foldrBucket f acc (BCons y ys) =
  f y (foldrBucket f acc ys)

insertInternal :: (Hashable a) => Bool -> a -> HS a -> HS a
insertInternal allowResize x hs =
  let idx = findIndex x (bucketCount hs)
      (buckets', inserted) = insertAt idx x (buckets hs)
      size' = if inserted then size hs + 1 else size hs
      updated = hs {buckets = buckets', size = size'}
   in if allowResize then ensureCapacity updated else updated

insertAt :: (Eq a) => Int -> a -> Buckets a -> (Buckets a, Bool)
insertAt _ _ BucketsNil = (BucketsNil, False)
insertAt idx x (BucketsCons bucket rest)
  | idx <= 0 =
      let (bucket', inserted) = insertIntoBucket x bucket
       in (BucketsCons bucket' rest, inserted)
  | otherwise =
      let (rest', inserted) = insertAt (idx - 1) x rest
       in (BucketsCons bucket rest', inserted)

insertIntoBucket :: (Eq a) => a -> Bucket a -> (Bucket a, Bool)
insertIntoBucket x bucket
  | bucketMember x bucket = (bucket, False)
  | otherwise = (BCons x bucket, True)

bucketMember :: (Eq a) => a -> Bucket a -> Bool
bucketMember _ BNil = False
bucketMember x (BCons y rest) = x == y || bucketMember x rest

ensureCapacity :: (Hashable a) => HS a -> HS a
ensureCapacity hs
  | bucketCount hs == 0 = hs
  | size hs <= loadFactorLimit = hs
  | otherwise = resize (bucketCount hs * 2) hs
  where
    loadFactorLimit = bucketCount hs * loadFactor

loadFactor :: Int
loadFactor = 2

resize :: (Hashable a) => Int -> HS a -> HS a
resize newCount hs =
  let fresh = emptyHS newCount
   in rehashBuckets (buckets hs) fresh

rehashBuckets :: (Hashable a) => Buckets a -> HS a -> HS a
rehashBuckets BucketsNil hs = hs
rehashBuckets (BucketsCons bucket rest) hs =
  let hs' = rehashBucket bucket hs
   in rehashBuckets rest hs'

rehashBucket :: (Hashable a) => Bucket a -> HS a -> HS a
rehashBucket BNil hs = hs
rehashBucket (BCons x xs) hs =
  let hs' = insertInternal False x hs
   in rehashBucket xs hs'

normalizeHS :: (Hashable a) => HS a -> HS a
normalizeHS hs
  | size hs <= 0 = emptyHS defaultBucketCount
  | otherwise =
      let target = canonicalBucketCount (size hs)
       in if bucketCount hs == target
            then hs
            else resize target hs

canonicalBucketCount :: Int -> Int
canonicalBucketCount sz
  | sz <= 0 = defaultBucketCount
  | otherwise =
      let minBuckets = ceilingDiv sz loadFactor
          candidate = nextPowerOfTwo minBuckets
       in max defaultBucketCount candidate

ceilingDiv :: Int -> Int -> Int
ceilingDiv n d
  | d <= 0 = error "ceilingDiv: non-positive divisor"
  | n <= 0 = 0
  | otherwise = (n + d - 1) `div` d

nextPowerOfTwo :: Int -> Int
nextPowerOfTwo n
  | n <= 1 = 1
  | otherwise = go 1
  where
    go acc
      | acc >= n = acc
      | otherwise = go (acc * 2)

mergeHS :: (Hashable a) => HS a -> HS a -> HS a
mergeHS lhs rhs =
  let lhsNorm = normalizeHS lhs
      rhsNorm = normalizeHS rhs
      insertFn acc x = insertInternal True x acc
      combined = foldlHS insertFn lhsNorm rhsNorm
   in normalizeHS combined

instance (Eq a, Hashable a) => Eq (HS a) where
  lhs == rhs =
    let lhsNorm = normalizeHS lhs
        rhsNorm = normalizeHS rhs
     in size lhsNorm == size rhsNorm
          && foldlHS (\acc x -> acc && memberHS x rhsNorm) True lhsNorm

instance (Eq a, Hashable a) => Semigroup (HS a) where
  (<>) = mergeHS

instance (Eq a, Hashable a) => Monoid (HS a) where
  mempty = emptyHS defaultBucketCount
  mappend = (<>)
