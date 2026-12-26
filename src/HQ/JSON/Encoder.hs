{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE NoImplicitPrelude #-}

module HQ.JSON.Encoder
  ( EncodeStyle (..),
    ValueOptions (..),
    encode,
    formatEvent,
    emitChunk,
    emitBuilder,
    emitRawBytes,
    emitRawOpen,
    emitRawTail,
    flushEmit,
    setPendingKey,
    discardPendingKey,
    outputBatchSize,
    Builder,
    Chunk (..),
    BSStream,
    EncodeContext (..),
    EncoderState (..),
    EmitState (..),
    initialEncoderState,
    initialEmitState,
    Raw (..),
    Join (..),
    EncoderConfig (..),
  )
where

import Data.Bits (Bits (..))
import Data.ByteString qualified as BS
import Data.ByteString.Builder (Builder, byteString, char7, charUtf8, integerDec, string7, stringUtf8, toLazyByteString)
import Data.Scientific (Scientific, base10Exponent, coefficient)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8Builder)
import Data.Text.Foreign (lengthWord8)
import HQ.JSON.Decoder.Core (NestDepth (..), deeper, initialDepth, isStringChar, shallower)
import HQ.JSON.Event (JSONEvent (..))
import Relude hiding (Compose, id, many, some, state)
import Streaming (Of, Stream)
import Streaming.Internal (Stream (..))
import Streaming.Prelude qualified as S

data EncoderConfig = EncoderConfig
  { outputStyle :: EncodeStyle,
    outputValueOptions :: ValueOptions
  }

-- | Output formatting style.
data EncodeStyle
  = -- | Compressed output with no whitespace.
    Compact
  | -- | Human-readable output using @n@ spaces per nesting
    -- level.
    Pretty Int
  deriving (Eq, Show)

-- | Render complete top-level string values without quotes or
-- escaping.  Strings nested inside containers, and object keys,
-- are unaffected.
data Raw = NoRaw | Raw deriving (Show, Eq)

-- | 'NoJoin' separates complete top-level values with a newline (like
-- jq); 'Join' concatenates them without separators (like @jq -j@).
data Join = NoJoin | Join deriving (Show, Eq)

-- | How back-to-back top-level values are rendered: newlines like
-- @jq@, and bare strings like @jq -r@.
data ValueOptions = ValueOptions Raw Join

-- | Container stack, head innermost. The 'Bool' marks a container that
-- already emitted a value; 'EncodeObjectAfterKey' awaits a key's value.
data EncodeContext
  = -- | Inside an array; 'True' once at least one element was emitted.
    EncodeArray Bool
  | -- | Inside an object; 'True' once at least one pair was emitted.
    EncodeObject Bool
  | -- | A key was just emitted; the next event is its value.
    EncodeObjectAfterKey

-- | Encoder state threaded through transcription: container contexts
-- plus their depth, kept in sync by construction (only 'formatEvent'
-- and 'closeContainer' reshape it). Output buffering lives in
-- 'EmitState', not here, so formatting stays pure.
data EncoderState = EncoderState [EncodeContext] NestDepth

initialEncoderState :: EncoderState
initialEncoderState = EncoderState [] initialDepth

-- | Output batching threshold; chunk boundaries never change bytes.
outputBatchSize :: Int
outputBatchSize = 65536

-- | Rewrite output accumulator: pending builder bytes plus the encoder
-- context. Events buffer here and flush as 'LByteString' once full.
-- The optional pending key defers an object-key emission until the
-- next value is actually emitted, so a deleted value drops its key.
data EmitState = EmitState Builder Int EncoderState (Maybe Text)

initialEmitState :: EmitState
initialEmitState = EmitState mempty 0 initialEncoderState Nothing

-- | Defer an object key until the next value emission.
setPendingKey :: Text -> EmitState -> EmitState
setPendingKey key (EmitState b s st _) = EmitState b s st (Just key)

-- | Drop a pending key that was never followed by a value emission.
discardPendingKey :: EmitState -> EmitState
discardPendingKey (EmitState b s st _) = EmitState b s st Nothing

-- | Append bytes to the pending builder, flushing once full.
{-# INLINE appendEmit #-}
appendEmit :: Builder -> Int -> Builder -> Int -> EncoderState -> Maybe Text -> BSStream IO EmitState
appendEmit b s pend pendSize st pending =
  let !pend' = pend <> b
      !pendSize' = pendSize + s
   in if pendSize' >= outputBatchSize
        then S.yield (toLazyByteString pend') >> pure (EmitState mempty 0 st pending)
        else pure (EmitState pend' pendSize' st pending)

-- | Buffer pre-encoded bytes without any separator bookkeeping.
emitBuilder :: Builder -> Int -> EmitState -> BSStream IO EmitState
emitBuilder b s (EmitState pend pendSize st pending) = appendEmit b s pend pendSize st pending

-- | Format one event and buffer it.
emitChunk :: EncoderConfig -> JSONEvent -> EmitState -> BSStream IO EmitState
emitChunk config event es@(EmitState pend pendSize st pending) = case pending of
  Just key -> do
    EmitState pend' pendSize' st' _ <- emitChunkRaw config (JSONObjectKey key) (EmitState pend pendSize st Nothing)
    emitChunkRaw config event (EmitState pend' pendSize' st' Nothing)
  Nothing -> emitChunkRaw config event es

-- | Emit a single event with no pending-key handling.
emitChunkRaw :: EncoderConfig -> JSONEvent -> EmitState -> BSStream IO EmitState
emitChunkRaw config event (EmitState pend pendSize st pending) =
  case formatEvent config st event of
    (Chunk b s, st') -> appendEmit b s pend pendSize st' pending

-- | Transcribe a pre-encoded scalar body exactly as 'formatEvent'
-- would for the equivalent scalar event, buffering the bytes.
-- Inlined: runs once per verbatim scalar on the raw take path.
{-# INLINE emitRawBytes #-}
emitRawBytes :: EncoderConfig -> Builder -> Int -> EmitState -> BSStream IO EmitState
emitRawBytes config bodyB bodyS es = do
  EmitState pend pendSize st _ <- flushPendingKey config es
  emitRawBytesRaw config bodyB bodyS (EmitState pend pendSize st Nothing)

{-# INLINE emitRawBytesRaw #-}
emitRawBytesRaw :: EncoderConfig -> Builder -> Int -> EmitState -> BSStream IO EmitState
emitRawBytesRaw (EncoderConfig style valueOpts) bodyB bodyS (EmitState pend pendSize st pending) =
  appendEmit (sepB <> bodyB <> finB) (sepS + bodyS + finS) pend pendSize st2 pending
  where
    (Chunk sepB sepS, st1) = beforeValue style st
    st2 = afterValue st1
    Chunk finB finS = finishTopValue joinOpt st2
    (ValueOptions _ joinOpt) = valueOpts

-- | Flush a pending key, if any.
flushPendingKey :: EncoderConfig -> EmitState -> BSStream IO EmitState
flushPendingKey config (EmitState pend pendSize st pending) = case pending of
  Just key -> emitChunkRaw config (JSONObjectKey key) (EmitState pend pendSize st Nothing)
  Nothing -> pure (EmitState pend pendSize st Nothing)

-- | Open a verbatim container body: the separator plus the opening
-- bracket. Split out so bounded-segment collection emits separators
-- once around the whole body instead of once per segment.
-- Inlined: runs once per verbatim container on the raw take path.
{-# INLINE emitRawOpen #-}
emitRawOpen :: EncoderConfig -> JSONEvent -> EmitState -> BSStream IO EmitState
emitRawOpen config open es = do
  EmitState pend pendSize st _ <- flushPendingKey config es
  emitRawOpenRaw config open (EmitState pend pendSize st Nothing)

{-# INLINE emitRawOpenRaw #-}
emitRawOpenRaw :: EncoderConfig -> JSONEvent -> EmitState -> BSStream IO EmitState
emitRawOpenRaw (EncoderConfig style _) open (EmitState pend pendSize st pending) =
  case beforeValue style st of
    (Chunk sepB sepS, st') ->
      let (brackB, brackS) = case open of
            JSONBeginArray -> (openBracket, 1)
            JSONBeginObject -> (openBrace, 1)
            _ -> (mempty, 0)
       in appendEmit (sepB <> brackB) (sepS + brackS) pend pendSize st' pending

-- | Close a verbatim container body: mark the parent non-empty and
-- emit the top-level separator. Split out so bounded-segment
-- collection composes byte-identically to one uninterrupted collect.
-- Inlined: runs once per verbatim container on the raw take path.
{-# INLINE emitRawTail #-}
emitRawTail :: EncoderConfig -> EmitState -> BSStream IO EmitState
emitRawTail (EncoderConfig _ (ValueOptions _ joinOpt)) (EmitState pend pendSize st pending) =
  let st' = afterValue st
      Chunk finB finS = finishTopValue joinOpt st'
   in appendEmit finB finS pend pendSize st' pending

-- | Flush pending bytes at end of document.
flushEmit :: EmitState -> BSStream IO EmitState
flushEmit es@(EmitState pend pendSize st _pending)
  | pendSize > 0 = S.yield (toLazyByteString pend) >> pure (EmitState mempty 0 st Nothing)
  | otherwise = pure es

-- | Encode a 'Scientific' in compact JSON-compatible form, directly to
-- a 'Chunk'.
--
-- GHC's 'show' instance for 'Scientific' produces "42.0" for integer
-- values and "1.0e10" for exponent notation, neither of which is valid
-- JSON.  This function formats numbers correctly without intermediate
-- 'Text'/'String' conversions and without @10 ^ expo@ bignum
-- multiplications: non-negative exponents append @expo@ ASCII zeros,
-- negative exponents splice the decimal point into the coefficient
-- digits.
encodeNumber :: Scientific -> Chunk
encodeNumber n
  | c == 0 = Chunk (char7 '0') 1
  | e >= 0 =
      let signB = if c < 0 then char7 '-' else mempty
          signLen = if c < 0 then 1 else 0
          mag = abs c
          digLen = integerDigits mag
          zerosB = zeroBytes e
       in Chunk (signB <> integerDec mag <> zerosB) (signLen + digLen + e)
  | otherwise =
      let signB = if c < 0 then char7 '-' else mempty
          signLen = if c < 0 then 1 else 0
          digits = show (abs c)
          len = length digits
          na = negate e
       in if len <= na
            then
              Chunk
                (signB <> string7 "0." <> zeroBytes (na - len) <> string7 digits)
                (signLen + 2 + na)
            else
              let (prefix, suffix) = splitAt (len - na) digits
               in Chunk
                    (signB <> string7 prefix <> char7 '.' <> string7 suffix)
                    (signLen + len + 1)
  where
    c = coefficient n
    e = base10Exponent n

-- | Replicated bytes as a builder.
replicateBytes :: Word8 -> Int -> Builder
replicateBytes w k
  | k <= 0 = mempty
  | otherwise = byteString (BS.replicate k w)

-- | ASCII @'0'@ bytes as a builder: a @memset@, like 'indentSpaces'.
zeroBytes :: Int -> Builder
zeroBytes = replicateBytes 0x30

-- | Decimal digit count of a non-zero magnitude. Small values (the
-- common case: ages, balances, ids) take 1-2 steps; large values loop
-- once per digit without allocating a digit string.
integerDigits :: Integer -> Int
integerDigits x = go x (0 :: Int)
  where
    go v !acc
      | v < 10 = acc + 1
      | otherwise = go (v `quot` 10) (acc + 1)

-- | Events to 'ByteString' chunks, flushing roughly every @cSize@ bytes.
-- Formats and buffers in one loop: there is no intermediate chunk
-- stream (one fewer 'S.next'/'S.yield' pair and no per-event box).
-- Specialized for IO (the only production monad): the generic loop
-- threads a 'Monad' dictionary through every event, and the lib/test
-- drivers all run at IO.
{-# INLINEABLE encode #-}
{-# SPECIALIZE encode :: EncoderConfig -> Int -> JSONStream IO r -> BSStream IO r #-}
encode :: (Monad m) => EncoderConfig -> Int -> JSONStream m r -> BSStream m r
encode config size = go initialEncoderState mempty 0
  where
    go :: (Monad m) => EncoderState -> Builder -> Int -> JSONStream m r -> BSStream m r
    go !st !builder !size' stream = do
      nextResult <- lift $ S.next stream
      case nextResult of
        Left r ->
          if size' == 0 then Return r else S.yield (flush builder) >> Return r
        Right (event, rest) ->
          let (Chunk eventChunk eventSize, st') = formatEvent config st event
              newSize = size' + eventSize
              newBuilder = builder <> eventChunk
           in if size' > 0 && newSize >= size
                then S.yield (flush newBuilder) >> go st' mempty 0 rest
                else go st' newBuilder newSize rest

    flush :: Builder -> LByteString
    flush = toLazyByteString

-- | Format a single event to a 'Chunk', threading the container
-- context. This is one step of 'encode', exposed so fused
-- pipelines can format events without an intermediate event stream.
formatEvent :: EncoderConfig -> EncoderState -> JSONEvent -> (Chunk, EncoderState)
formatEvent config@(EncoderConfig style (ValueOptions rawOpt joinOpt)) st event =
  case event of
    e | e == JSONEndArray || e == JSONEndObject -> closeContainerAndFinish
    JSONBeginArray -> openWith openBracket (EncodeArray False)
    JSONBeginObject -> openWith openBrace (EncodeObject False)
    JSONObjectKey _ -> case beforeKey style st of
      (Chunk sepB sepS, st') -> case encodeEvent event of
        Chunk evB evS -> (Chunk (sepB <> evB) (sepS + evS), st')
    _ -> case valueChunk event st of
      Chunk evB evS -> emitChunkBytes config st evB evS
  where
    closeContainerAndFinish = case closeContainer style st of
      (Chunk sepB sepS, st') -> case finishTopValue joinOpt st' of
        Chunk finB finS -> (Chunk (sepB <> finB) (sepS + finS), st')

    -- Shared shape of the two container opens: separator, bracket,
    -- and a fresh empty context.
    openWith :: Builder -> EncodeContext -> (Chunk, EncoderState)
    openWith brack ctx = case beforeValue style st of
      (Chunk sepB sepS, st') ->
        (Chunk (sepB <> brack) (sepS + 1), pushCtx ctx st')

    -- Push one container context, tracking depth alongside.
    pushCtx :: EncodeContext -> EncoderState -> EncoderState
    pushCtx ctx (EncoderState ctxs depth) =
      EncoderState (ctx : ctxs) (deeper depth)

    -- Render one value event, honoring raw top-level string output.
    valueChunk :: JSONEvent -> EncoderState -> Chunk
    valueChunk (JSONString text) (EncoderState valueCtxs _)
      | rawOpt == Raw && null valueCtxs = encodeRawString text
    valueChunk ev _ = encodeEvent ev

-- | Separator after a complete top-level value: newline unless 'Join'.
finishTopValue :: Join -> EncoderState -> Chunk
finishTopValue joinOpt (EncoderState ctxs' _)
  | joinOpt == NoJoin && null ctxs' = Chunk newline 1
  | otherwise = Chunk mempty 0

-- | Pure core shared by 'formatEvent' and 'emitRawBytes': wrap a
-- pre-encoded scalar body with its separator and top-level finish.
emitChunkBytes ::
  EncoderConfig -> EncoderState -> Builder -> Int -> (Chunk, EncoderState)
emitChunkBytes (EncoderConfig style valueOpts) st bodyB bodyS =
  (Chunk (sepB <> bodyB <> finB) (sepS + bodyS + finS), st2)
  where
    (Chunk sepB sepS, st1) = beforeValue style st
    st2 = afterValue st1
    Chunk finB finS = finishTopValue joinOpt st2
    (ValueOptions _ joinOpt) = valueOpts

beforeKey :: EncodeStyle -> EncoderState -> (Chunk, EncoderState)
beforeKey style st@(EncoderState ctxs depth) = case ctxs of
  EncodeObject seen : rest ->
    ( elementSeparator style seen depth,
      EncoderState (EncodeObjectAfterKey : rest) depth
    )
  -- A key outside a container; emit it bare.
  _ -> (Chunk mempty 0, st)

-- | The structural pieces to emit before a value (a scalar or a
-- container opening).  The context is left unchanged; 'afterValue'
-- marks the parent non-empty once the value has arrived, or when a
-- nested container closes.
beforeValue :: EncodeStyle -> EncoderState -> (Chunk, EncoderState)
beforeValue style st@(EncoderState ctxs depth) = case ctxs of
  EncodeObjectAfterKey : _ -> (colonSeparator style, st)
  EncodeArray seen : _ -> member seen
  -- A value where a key was expected (malformed input); recover by
  -- treating it as an additional array-like member.
  EncodeObject seen : _ -> member seen
  -- A top-level value; no separator.
  [] -> (Chunk mempty 0, st)
  where
    member seen = (elementSeparator style seen depth, st)

-- | After a value was emitted, mark the innermost container non-empty.
afterValue :: EncoderState -> EncoderState
afterValue (EncoderState ctxs depth) = EncoderState (mark ctxs) depth
  where
    mark = \case
      [] -> []
      EncodeArray _ : rest -> EncodeArray True : rest
      EncodeObject _ : rest -> EncodeObject True : rest
      EncodeObjectAfterKey : rest -> EncodeObject True : rest

-- | Emit the closing delimiter for a container, then pop it and mark
-- the parent container as having received a value.
closeContainer :: EncodeStyle -> EncoderState -> (Chunk, EncoderState)
closeContainer _ st@(EncoderState [] _) = (Chunk mempty 0, st)
closeContainer style (EncoderState (ctx : rest) depth) =
  let depth' = shallower depth
   in (closingDelimiter style depth' ctx, afterValue (EncoderState rest depth'))

-- | The closing delimiter of the innermost container.  An empty
-- container stays on one line; a non-empty one is closed on its own
-- line, indented to the depth of the container itself (the parent
-- depth).
closingDelimiter :: EncodeStyle -> NestDepth -> EncodeContext -> Chunk
closingDelimiter style (NestDepth depth) ctx = case ctx of
  EncodeArray seen -> close seen ']'
  EncodeObject seen -> close seen '}'
  EncodeObjectAfterKey -> close True '}'
  where
    close seen delim = case style of
      Pretty width
        | seen ->
            let size = width * depth
             in Chunk (newline <> indentSpaces size <> char7 delim) (size + 2)
      _ -> Chunk (char7 delim) 1

-- | The chunk emitted before an array element or an object key.
--
-- In 'Compact' mode this is just a comma (or nothing for the first
-- item); in 'Pretty' mode a newline (preceded by a comma except for the
-- first item) and indentation to @depth@.
elementSeparator :: EncodeStyle -> Bool -> NestDepth -> Chunk
elementSeparator Compact seen _ = if seen then Chunk comma 1 else Chunk mempty 0
elementSeparator (Pretty width) seen (NestDepth depth) =
  let size = width * depth
      skip = if seen then 0 else 1
   in if size <= 254
        then
          Chunk
            (byteString $ BS.take (size + 2 - skip) (BS.drop skip sepPadding))
            (size + 2 - skip)
        else
          Chunk
            ((if seen then commaNewline else newline) <> indentSpaces size)
            (size + 1 + fromEnum seen)

sepPadding :: BS.ByteString
sepPadding = BS.pack (44 : 10 : replicate 254 32)

-- | Indentation via O(1) slices of a shared padding string.
indentPadding :: BS.ByteString
indentPadding = BS.replicate 256 0x20

indentSpaces :: Int -> Builder
indentSpaces size
  | size <= BS.length indentPadding = byteString (BS.take size indentPadding)
  | otherwise = replicateBytes 0x20 size

-- | Shared output fragments, built once and reused per event.
commaNewline, newline, colonSpace, colon :: Builder
commaNewline = string7 ",\n"
newline = char7 '\n'
colonSpace = string7 ": "
colon = char7 ':'

comma :: Builder
comma = char7 ','

openBrace, closeBrace, openBracket, closeBracket :: Builder
openBrace = char7 '{'
closeBrace = char7 '}'
openBracket = char7 '['
closeBracket = char7 ']'

jsonNull, jsonTrue, jsonFalse :: Builder
jsonNull = string7 "null"
jsonTrue = string7 "true"
jsonFalse = string7 "false"

-- | The chunk emitted between an object key and its value.
colonSeparator :: EncodeStyle -> Chunk
colonSeparator Compact = Chunk colon 1
colonSeparator (Pretty _) = Chunk colonSpace 2

-- | An output fragment with its size. The size is a flush heuristic
-- (character count, not exact bytes for non-ASCII), so chunk
-- boundaries may shift with content; output bytes are unaffected.
-- Strict fields plus strict 'case' deconstruction keep every component
-- thunk-free.
data Chunk = Chunk {chunkBuilder :: Builder, chunkSize :: Int}

instance Semigroup Chunk where
  Chunk b1 s1 <> Chunk b2 s2 = let !s = s1 + s2 in Chunk (b1 <> b2) s

instance Monoid Chunk where mempty = Chunk mempty 0

encodeEvent :: JSONEvent -> Chunk
encodeEvent = \case
  JSONBeginObject -> Chunk openBrace 1
  JSONEndObject -> Chunk closeBrace 1
  JSONBeginArray -> Chunk openBracket 1
  JSONEndArray -> Chunk closeBracket 1
  JSONNull -> Chunk jsonNull 4
  JSONBool True -> Chunk jsonTrue 4
  JSONBool False -> Chunk jsonFalse 5
  JSONNumber n -> encodeNumber n
  JSONObjectKey text -> encodeString text
  JSONString text -> encodeString text

encodeString :: Text -> Chunk
encodeString text
  | Text.all isStringChar text =
      Chunk (char7 '"' <> encodeUtf8Builder text <> char7 '"') (lengthWord8 text + 2)
  | otherwise = case encodeStringBody text of
      Chunk body bodySize -> Chunk (char7 '"' <> body <> char7 '"') (bodySize + 2)

encodeRawString :: Text -> Chunk
encodeRawString text =
  Chunk (stringUtf8 (toString text)) (Text.length text)

-- | String body; safe runs share the input slice (no copy).
encodeStringBody :: Text -> Chunk
encodeStringBody text = let Chunk b s = go text in Chunk b s
  where
    go t
      | Text.null t = mempty
      | otherwise =
          let (safe, rest) = Text.span isStringChar t
              -- Estimated size (chars, not bytes): exact enough to drive
              -- flush decisions, and free, unlike a byte-counting pass.
              safeChunk = Chunk (encodeUtf8Builder safe) (Text.length safe)
           in case Text.uncons rest of
                Nothing -> safeChunk
                Just (c, rest') ->
                  safeChunk <> encodeEscapedChar c <> go rest'

encodeEscapedChar :: Char -> Chunk
encodeEscapedChar = \case
  '"' -> Chunk (string7 "\\\"") 2
  '\\' -> Chunk (string7 "\\\\") 2
  '\b' -> Chunk (string7 "\\b") 2
  '\f' -> Chunk (string7 "\\f") 2
  '\n' -> Chunk (string7 "\\n") 2
  '\r' -> Chunk (string7 "\\r") 2
  '\t' -> Chunk (string7 "\\t") 2
  c
    | c < '\x20' -> Chunk (encodeUnicodeEscape $ fromEnum c) 6
    | otherwise ->
        let size = utf8CharSize c
         in Chunk (charUtf8 c) size

encodeUnicodeEscape :: Int -> Builder
encodeUnicodeEscape n =
  string7 "\\u"
    <> char7 (hexDigit ((n `shiftR` 12) .&. 0xf))
    <> char7 (hexDigit ((n `shiftR` 8) .&. 0xf))
    <> char7 (hexDigit ((n `shiftR` 4) .&. 0xf))
    <> char7 (hexDigit (n .&. 0xf))

hexDigit :: Int -> Char
hexDigit x
  | x < 10 = toEnum (fromEnum '0' + x)
  | otherwise = toEnum (fromEnum 'a' + x - 10)

utf8CharSize :: Char -> Int
utf8CharSize c
  | n <= 0x7f = 1
  | n <= 0x7ff = 2
  | n <= 0xffff = 3
  | otherwise = 4
  where
    n = fromEnum c

type JSONStream m r = Stream (Of JSONEvent) m r

type BSStream m r = Stream (Of LByteString) m r
