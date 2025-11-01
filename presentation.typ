#import "@preview/touying:0.6.1": *
#import themes.university: *

#show: university-theme.with(
  aspect-ratio: "16-9",
  config-info(
    title: [Models in Big Data],
    author: [Vivian Ludrick],
    institution: [Fr. Conceicao Rodrigues College of Engineering, Bandra],
  ),
)

#title-slide()

= Bloom Filters

== What is a Bloom Filter?

=== Definition

A *Bloom Filter* is a probabilistic data structure used to test whether an element is *possibly in a set* or *definitely not in a set*.

=== Key Features

- *Space-efficient* – uses bit arrays instead of full storage
- *Fast lookups* – constant-time insert and query
- *Probabilistic* – may yield false positives, but no false negatives

#pagebreak()

=== How It Works

+ *Initialize* a bit array of size \(m\) with all 0s
+ Use $k$ independent hash functions to map an item to \(k\) bit positions
+ On *insertion*, set those bits to 1
+ On *lookup*:
  - If all corresponding bits are 1 → item *may exist*
  - If any bit is 0 → item *definitely does not exist*

== Example of Operation

=== Setup

- Bit array of size *10*
- *2 hash functions* → $h_1(x), h_2(x)$

#pause

=== Insert "apple"

$ h_1("apple") = 3, quad h_2("apple") = 7 $

→ Set bits *3* and *7*

#pause

=== Insert "banana"

$ h_1("banana") = 1, quad h_2("banana") = 7 $

→ Set bits *1* and *7*

#pagebreak()

=== Check "apple"

Bits *3* & *7* → both 1

→ *Maybe present* ✓

#pause

=== Check "grape"

One bit is 0

→ *Definitely not present* ✗

== Real-World Use Cases & Caveats

=== Use Cases in Big Data

*Databases & Caches:*
- Quickly check if a key exists before accessing disk
- Examples: Redis, Cassandra

#pause

*Networking:*
- Detect malicious URLs or spam
- Example: Chrome Safe Browsing

#pause

*Distributed Systems:*
- Membership tests in peer-to-peer networks
- MapReduce frameworks for duplicate removal

#pagebreak()

=== Big Data Applications

*Financial Fraud Detection:*
- Fast transaction verification
- Checking suspicious payment locations

#pause

*Bioinformatics:*
- DNA sequencing and genome data storage
- Efficient querying of large genomic datasets

#pause

*Ad Placement & Retail:*
- Tracking user interactions with ads
- Product recommendation filtering

#pagebreak()


= DGIM Algorithm

== What is the DGIM Algorithm?

=== Definition

The *DGIM Algorithm* (Datar-Gionis-Indyk-Motwani) is a space-efficient streaming algorithm used to count the number of 1's in a sliding window over a binary data stream with bounded error.

=== Key Features

- *Space-efficient* – uses logarithmic space instead of storing entire window
- *Approximate counting* – provides results within 50% error bound
- *Stream processing* – handles infinite data streams efficiently
- *Sliding window* – maintains counts over the most recent N elements

#pagebreak()

=== How It Works

+ Divide the stream into *buckets* representing consecutive 1's
+ Each bucket stores:
  - *Size* (power of 2: 1, 2, 4, 8, ...)
  - *Timestamp* of the most recent bit
+ Maintain at most *2 buckets* of each size
+ When a new 1 arrives, create a bucket of size 1
+ *Merge* two oldest buckets of the same size into one larger bucket
+ Drop buckets that fall outside the window

== Example of Operation

=== Setup

- Sliding window size $ N = 10 $
- Binary stream: $ 1, 0, 1, 1, 0, 1, 1, 1, 0, 1 $
- Track buckets with sizes that are powers of 2

#pagebreak()

=== Processing Stream

*Initial state:* Empty

$ text("Stream: ") 1 $
→ Create bucket of size 1 at timestamp 1

#pause

$ text("Stream: ") 1, 0, 1 $
→ Two buckets of size 1 (timestamps 1, 3)

#pause

$ text("Stream: ") 1, 0, 1, 1 $
→ Three buckets of size 1 → Merge two into one bucket of size 2

#pagebreak()

=== Counting 1's in Window

+ Sum all bucket sizes fully within window
+ Add *half* the size of the oldest (partially outside) bucket
+ This gives an approximate count with ≤ 50% error

#pause

*Example buckets:*
- Bucket 1: Size 1, timestamp 10
- Bucket 2: Size 2, timestamp 8
- Bucket 3: Size 4, timestamp 4

#pause

*Count calculation:*
$ text("Count") = 1 + 2 + 4/2 = 5 $

== Real-World Use Cases & Caveats

=== Use Cases in Big Data

*Network Traffic Analysis:*
- Count active connections in recent time window
- Monitor packet loss rates over sliding intervals

#pause

*Click Stream Analytics:*
- Track user activity over last N minutes
- Calculate engagement metrics in real-time

#pause

*IoT & Sensor Networks:*
- Count sensor triggers in recent time windows
- Monitor device activity patterns

#pagebreak()

=== Big Data Stream Processing

*Social Media Analytics:*
- Count mentions, hashtags in recent time periods
- Trending topic detection over sliding windows

#pause

*Financial Systems:*
- Transaction frequency monitoring
- Real-time fraud pattern detection

#pause

*Log Analysis:*
- Error rate monitoring in recent logs
- System health metrics over sliding windows

#pagebreak()



#align(center)[
== Resources
  Github: https://github.com/vivalchemy/bda-models
]

#pagebreak()

#align(center)[
  = Thank You!
]
