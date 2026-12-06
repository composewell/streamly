# Adding Streams Dynamically

Streams can be added dynamically to `parConcatMap` if it reads its input
from a queue of streams. Any thread can add a stream to the queue while the
output stream is being consumed, and `parConcatMap` evaluates the new stream
concurrently with the streams added earlier.

The examples use the following imports:

```haskell docspec
>>> import Control.Concurrent (forkIO, threadDelay)
>>> import Control.Concurrent.Chan (newChan, readChan, writeChan)
>>> import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
>>> import Data.List (sort)
>>> import qualified Streamly.Data.Fold as Fold
>>> import qualified Streamly.Data.Stream.Prelude as Stream
```

## Adding streams

A queue of streams is the input of `parConcatMap`:

```haskell docspec
>>> :{
fromQueue q =
    let next _ = fmap (\x -> (x, ())) <$> readChan q
        cfg = Stream.eager True . Stream.interleaved True
     in Stream.parConcatMap cfg id $ Stream.unfoldrM next ()
:}
```

The operations on the queue are:

* `writeChan q (Just stream)` adds a stream. When all the streams have ended,
  the output stream waits for more streams to be added.
* `writeChan q Nothing` ends the input. The output stream ends when all the
  streams added earlier have ended.

The operations are processed in the order in which they are queued, by a
worker which waits for the queue. Therefore, `maxThreads` and `maxBuffer`
must be at least 2. An operation is delayed if no worker is available
because of these limits, or if the output buffer is full. A stream added
after the output stream has ended is ignored.

With the `interleaved` option, an endless stream does not keep the queue, or
the other streams, waiting when the consumer is slow.

In the following example, another thread adds two streams and then ends the
input:

```haskell docspec
>>> :{
example1 = do
    q <- newChan
    _ <- forkIO $ do
        writeChan q (Just (Stream.fromList [1, 2 :: Int]))
        threadDelay 100000
        writeChan q (Just (Stream.fromList [3]))
        writeChan q Nothing
    Stream.fold Fold.toList $ fromQueue q
:}
>>> sort <$> example1
[1,2,3]
```

## Stopping all the streams

To stop all the streams from the queue, add a stream that stops the channel
when it ends. The `onStop` option of a stream specifies what the channel does
when the stream ends. The queue then holds pairs of a stream config modifier
and a stream, and `parConcatMapWith` evaluates them:

```haskell docspec
>>> :{
fromQueueWith q =
    let next _ = fmap (\x -> (x, ())) <$> readChan q
        cfg = Stream.eager True . Stream.interleaved True
     in Stream.parConcatMapWith cfg fst snd $ Stream.unfoldrM next ()
:}
```

The operations on the queue are:

* `writeChan q (Just (id, stream))` adds a stream. Its `onStop` is the
  default, `Ignore`, the other streams continue when it ends.
* `writeChan q Nothing` ends the input, as in `fromQueue`.
* `writeChan q (Just (Stream.onStop Stream.Shutdown, Stream.nil))` stops all
  the streams, yields the output in the buffer and ends the output stream
  after all the workers have stopped.
* `writeChan q (Just (Stream.onStop Stream.Abort, Stream.nil))` is like
  `Shutdown`, but the output stream ends without waiting for the workers to
  stop.

In the following example, the second stream waits for ten seconds before
yielding. `Shutdown` stops it before it yields:

```haskell docspec
>>> :{
example2 = do
    q <- newChan
    let add = writeChan q . Just
        slow = Stream.fromEffect (threadDelay 10000000 >> pure 0)
    add (id, Stream.fromList [1, 2 :: Int])
    add (id, slow)
    _ <- forkIO $ do
        threadDelay 100000
        add (Stream.onStop Stream.Shutdown, Stream.nil)
    Stream.fold Fold.toList $ fromQueueWith q
:}
>>> sort <$> example2
[1,2]
```

## Removing a stream

To remove a stream, evaluate it in its own channel along with a stream that
waits for a signal and then stops the channel:

```haskell docspec
>>> :{
removable wait stream =
    Stream.parListWith (Stream.eager True . Stream.interleaved True)
        [ (Stream.onStop Stream.Shutdown, stream)
        , (Stream.onStop Stream.Abort, Stream.before wait Stream.nil)
        ]
:}
```

`wait` is an action that blocks until the stream is to be removed, for
example, `readMVar` on an empty `MVar`. The channel of `removable` ends when
`stream` ends or when `wait` returns. Each removable stream uses an
additional channel.

In the following example, the slow stream is removed after 100 ms, and the
output stream then ends:

```haskell docspec
>>> :{
example3 = do
    q <- newChan
    signal <- newEmptyMVar
    let add = writeChan q . Just
        slow = Stream.fromEffect (threadDelay 10000000 >> pure 0)
    add (Stream.fromList [1, 2 :: Int])
    add (removable (readMVar signal) slow)
    _ <- forkIO $ do
        threadDelay 100000
        putMVar signal ()
        writeChan q Nothing
    Stream.fold Fold.toList $ fromQueue q
:}
>>> sort <$> example3
[1,2]
```
