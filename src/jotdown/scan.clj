(ns jotdown.scan
  "What the parser asks of a byte or a character: its class, as CommonMark names
  them. The source is read as a UTF-8 byte array, and the scans that run over
  it are native regions: where a byte is, where a line ends, where the inline
  pass stops next.

  A character's class is Rust's (`char::is_whitespace` is Unicode's White_Space,
  not Java's, which leaves the no-break space out), so both parsers delimit
  alike."
  (:refer-clojure :exclude [find])
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [jolt.native :refer [native defnative]]))

;; ---- Bytes ----------------------------------------------------------------

(defn is-space
  "A space or a tab."
  [^long b]
  (or (== b 32) (== b 9)))

(defn is-blank
  "A space, a tab or a line ending."
  [^long b]
  (or (== b 32) (== b 9) (== b 10) (== b 13) (== b 0x0b) (== b 0x0c)))

(defn is-ascii-punct
  [^long b]
  (or (<= 33 b 47) (<= 58 b 64) (<= 91 b 96) (<= 123 b 126)))

(defn is-ascii-alphanumeric
  [^long b]
  (or (<= 48 b 57) (<= 65 b 90) (<= 97 b 122)))

(defn is-ascii-alphabetic
  [^long b]
  (or (<= 65 b 90) (<= 97 b 122)))

(defn is-ascii-digit
  [^long b]
  (<= 48 b 57))

(defn is-ascii-uppercase
  [^long b]
  (<= 65 b 90))

(defn is-ascii-lowercase
  [^long b]
  (<= 97 b 122))

(defn is-ascii-hexdigit
  [^long b]
  (or (<= 48 b 57) (<= 65 b 70) (<= 97 b 102)))

(defn is-ascii-letter
  [^long b]
  (or (<= 65 b 90) (<= 97 b 122)))

(defn ascii-upper
  [^long b]
  (if (<= 97 b 122) (- b 32) b))

(defn ascii-lower
  [^long b]
  (if (<= 65 b 90) (+ b 32) b))

(defn digit-of
  "The value of the ASCII byte `b` in `radix`, or -1 when it is no digit of it."
  [^long b ^long radix]
  (let [d (cond
            (<= 48 b 57) (- b 48)
            (<= 97 b 122) (+ 10 (- b 97))
            (<= 65 b 90) (+ 10 (- b 65))
            :else 99)]
    (if (< d radix) d -1)))

;; ---- Characters -----------------------------------------------------------

;; Unicode punctuation beyond ASCII for the inline pass: general categories P and S,
;; as sorted, disjoint ranges of code points [first last]. Searched by halves
;; (`is-punct`). The same 351 ranges as flowdown's data/punct.bin (Unicode 17),
;; which its npm package writes from the test its own parser makes, `\p{P}` and
;; `\p{S}`, so both parsers delimit emphasis alike.
(def unicode-punct
  [[0x00a1 0x00a9] [0x00ab 0x00ac] [0x00ae 0x00b1] [0x00b4 0x00b4] [0x00b6 0x00b8] [0x00bb 0x00bb]
   [0x00bf 0x00bf] [0x00d7 0x00d7] [0x00f7 0x00f7] [0x02c2 0x02c5] [0x02d2 0x02df] [0x02e5 0x02eb]
   [0x02ed 0x02ed] [0x02ef 0x02ff] [0x0375 0x0375] [0x037e 0x037e] [0x0384 0x0385] [0x0387 0x0387]
   [0x03f6 0x03f6] [0x0482 0x0482] [0x055a 0x055f] [0x0589 0x058a] [0x058d 0x058f] [0x05be 0x05be]
   [0x05c0 0x05c0] [0x05c3 0x05c3] [0x05c6 0x05c6] [0x05f3 0x05f4] [0x0606 0x060f] [0x061b 0x061b]
   [0x061d 0x061f] [0x066a 0x066d] [0x06d4 0x06d4] [0x06de 0x06de] [0x06e9 0x06e9] [0x06fd 0x06fe]
   [0x0700 0x070d] [0x07f6 0x07f9] [0x07fe 0x07ff] [0x0830 0x083e] [0x085e 0x085e] [0x0888 0x0888]
   [0x0964 0x0965] [0x0970 0x0970] [0x09f2 0x09f3] [0x09fa 0x09fb] [0x09fd 0x09fd] [0x0a76 0x0a76]
   [0x0af0 0x0af1] [0x0b70 0x0b70] [0x0bf3 0x0bfa] [0x0c77 0x0c77] [0x0c7f 0x0c7f] [0x0c84 0x0c84]
   [0x0d4f 0x0d4f] [0x0d79 0x0d79] [0x0df4 0x0df4] [0x0e3f 0x0e3f] [0x0e4f 0x0e4f] [0x0e5a 0x0e5b]
   [0x0f01 0x0f17] [0x0f1a 0x0f1f] [0x0f34 0x0f34] [0x0f36 0x0f36] [0x0f38 0x0f38] [0x0f3a 0x0f3d]
   [0x0f85 0x0f85] [0x0fbe 0x0fc5] [0x0fc7 0x0fcc] [0x0fce 0x0fda] [0x104a 0x104f] [0x109e 0x109f]
   [0x10fb 0x10fb] [0x1360 0x1368] [0x1390 0x1399] [0x1400 0x1400] [0x166d 0x166e] [0x169b 0x169c]
   [0x16eb 0x16ed] [0x1735 0x1736] [0x17d4 0x17d6] [0x17d8 0x17db] [0x1800 0x180a] [0x1940 0x1940]
   [0x1944 0x1945] [0x19de 0x19ff] [0x1a1e 0x1a1f] [0x1aa0 0x1aa6] [0x1aa8 0x1aad] [0x1b4e 0x1b4f]
   [0x1b5a 0x1b6a] [0x1b74 0x1b7f] [0x1bfc 0x1bff] [0x1c3b 0x1c3f] [0x1c7e 0x1c7f] [0x1cc0 0x1cc7]
   [0x1cd3 0x1cd3] [0x1fbd 0x1fbd] [0x1fbf 0x1fc1] [0x1fcd 0x1fcf] [0x1fdd 0x1fdf] [0x1fed 0x1fef]
   [0x1ffd 0x1ffe] [0x2010 0x2027] [0x2030 0x205e] [0x207a 0x207e] [0x208a 0x208e] [0x20a0 0x20c1]
   [0x2100 0x2101] [0x2103 0x2106] [0x2108 0x2109] [0x2114 0x2114] [0x2116 0x2118] [0x211e 0x2123]
   [0x2125 0x2125] [0x2127 0x2127] [0x2129 0x2129] [0x212e 0x212e] [0x213a 0x213b] [0x2140 0x2144]
   [0x214a 0x214d] [0x214f 0x214f] [0x218a 0x218b] [0x2190 0x2429] [0x2440 0x244a] [0x249c 0x24e9]
   [0x2500 0x2775] [0x2794 0x2b73] [0x2b76 0x2bff] [0x2ce5 0x2cea] [0x2cf9 0x2cfc] [0x2cfe 0x2cff]
   [0x2d70 0x2d70] [0x2e00 0x2e2e] [0x2e30 0x2e5d] [0x2e80 0x2e99] [0x2e9b 0x2ef3] [0x2f00 0x2fd5]
   [0x2ff0 0x2fff] [0x3001 0x3004] [0x3008 0x3020] [0x3030 0x3030] [0x3036 0x3037] [0x303d 0x303f]
   [0x309b 0x309c] [0x30a0 0x30a0] [0x30fb 0x30fb] [0x3190 0x3191] [0x3196 0x319f] [0x31c0 0x31e5]
   [0x31ef 0x31ef] [0x3200 0x321e] [0x322a 0x3247] [0x3250 0x3250] [0x3260 0x327f] [0x328a 0x32b0]
   [0x32c0 0x33ff] [0x4dc0 0x4dff] [0xa490 0xa4c6] [0xa4fe 0xa4ff] [0xa60d 0xa60f] [0xa673 0xa673]
   [0xa67e 0xa67e] [0xa6f2 0xa6f7] [0xa700 0xa716] [0xa720 0xa721] [0xa789 0xa78a] [0xa828 0xa82b]
   [0xa836 0xa839] [0xa874 0xa877] [0xa8ce 0xa8cf] [0xa8f8 0xa8fa] [0xa8fc 0xa8fc] [0xa92e 0xa92f]
   [0xa95f 0xa95f] [0xa9c1 0xa9cd] [0xa9de 0xa9df] [0xaa5c 0xaa5f] [0xaa77 0xaa79] [0xaade 0xaadf]
   [0xaaf0 0xaaf1] [0xab5b 0xab5b] [0xab6a 0xab6b] [0xabeb 0xabeb] [0xfb29 0xfb29] [0xfbb2 0xfbd2]
   [0xfd3e 0xfd4f] [0xfd90 0xfd91] [0xfdc8 0xfdcf] [0xfdfc 0xfdff] [0xfe10 0xfe19] [0xfe30 0xfe52]
   [0xfe54 0xfe66] [0xfe68 0xfe6b] [0xff01 0xff0f] [0xff1a 0xff20] [0xff3b 0xff40] [0xff5b 0xff65]
   [0xffe0 0xffe6] [0xffe8 0xffee] [0xfffc 0xfffd] [0x10100 0x10102] [0x10137 0x1013f] [0x10179 0x10189]
   [0x1018c 0x1018e] [0x10190 0x1019c] [0x101a0 0x101a0] [0x101d0 0x101fc] [0x1039f 0x1039f] [0x103d0 0x103d0]
   [0x1056f 0x1056f] [0x10857 0x10857] [0x10877 0x10878] [0x1091f 0x1091f] [0x1093f 0x1093f] [0x10a50 0x10a58]
   [0x10a7f 0x10a7f] [0x10ac8 0x10ac8] [0x10af0 0x10af6] [0x10b39 0x10b3f] [0x10b99 0x10b9c] [0x10d6e 0x10d6e]
   [0x10d8e 0x10d8f] [0x10ead 0x10ead] [0x10ed0 0x10ed8] [0x10f55 0x10f59] [0x10f86 0x10f89] [0x11047 0x1104d]
   [0x110bb 0x110bc] [0x110be 0x110c1] [0x11140 0x11143] [0x11174 0x11175] [0x111c5 0x111c8] [0x111cd 0x111cd]
   [0x111db 0x111db] [0x111dd 0x111df] [0x11238 0x1123d] [0x112a9 0x112a9] [0x113d4 0x113d5] [0x113d7 0x113d8]
   [0x1144b 0x1144f] [0x1145a 0x1145b] [0x1145d 0x1145d] [0x114c6 0x114c6] [0x115c1 0x115d7] [0x11641 0x11643]
   [0x11660 0x1166c] [0x116b9 0x116b9] [0x1173c 0x1173f] [0x1183b 0x1183b] [0x11944 0x11946] [0x119e2 0x119e2]
   [0x11a3f 0x11a46] [0x11a9a 0x11a9c] [0x11a9e 0x11aa2] [0x11b00 0x11b09] [0x11be1 0x11be1] [0x11c41 0x11c45]
   [0x11c70 0x11c71] [0x11ef7 0x11ef8] [0x11f43 0x11f4f] [0x11fd5 0x11ff1] [0x11fff 0x11fff] [0x12470 0x12474]
   [0x12ff1 0x12ff2] [0x16a6e 0x16a6f] [0x16af5 0x16af5] [0x16b37 0x16b3f] [0x16b44 0x16b45] [0x16d6d 0x16d6f]
   [0x16e97 0x16e9a] [0x16fe2 0x16fe2] [0x1bc9c 0x1bc9c] [0x1bc9f 0x1bc9f] [0x1cc00 0x1ccef] [0x1ccfa 0x1ccfc]
   [0x1cd00 0x1ceb3] [0x1ceba 0x1ced0] [0x1cee0 0x1cef0] [0x1cf50 0x1cfc3] [0x1d000 0x1d0f5] [0x1d100 0x1d126]
   [0x1d129 0x1d164] [0x1d16a 0x1d16c] [0x1d183 0x1d184] [0x1d18c 0x1d1a9] [0x1d1ae 0x1d1ea] [0x1d200 0x1d241]
   [0x1d245 0x1d245] [0x1d300 0x1d356] [0x1d6c1 0x1d6c1] [0x1d6db 0x1d6db] [0x1d6fb 0x1d6fb] [0x1d715 0x1d715]
   [0x1d735 0x1d735] [0x1d74f 0x1d74f] [0x1d76f 0x1d76f] [0x1d789 0x1d789] [0x1d7a9 0x1d7a9] [0x1d7c3 0x1d7c3]
   [0x1d800 0x1d9ff] [0x1da37 0x1da3a] [0x1da6d 0x1da74] [0x1da76 0x1da83] [0x1da85 0x1da8b] [0x1e14f 0x1e14f]
   [0x1e2ff 0x1e2ff] [0x1e5ff 0x1e5ff] [0x1e95e 0x1e95f] [0x1ecac 0x1ecac] [0x1ecb0 0x1ecb0] [0x1ed2e 0x1ed2e]
   [0x1eef0 0x1eef1] [0x1f000 0x1f02b] [0x1f030 0x1f093] [0x1f0a0 0x1f0ae] [0x1f0b1 0x1f0bf] [0x1f0c1 0x1f0cf]
   [0x1f0d1 0x1f0f5] [0x1f10d 0x1f1ad] [0x1f1e6 0x1f202] [0x1f210 0x1f23b] [0x1f240 0x1f248] [0x1f250 0x1f251]
   [0x1f260 0x1f265] [0x1f300 0x1f6d8] [0x1f6dc 0x1f6ec] [0x1f6f0 0x1f6fc] [0x1f700 0x1f7d9] [0x1f7e0 0x1f7eb]
   [0x1f7f0 0x1f7f0] [0x1f800 0x1f80b] [0x1f810 0x1f847] [0x1f850 0x1f859] [0x1f860 0x1f887] [0x1f890 0x1f8ad]
   [0x1f8b0 0x1f8bb] [0x1f8c0 0x1f8c1] [0x1f8d0 0x1f8d8] [0x1f900 0x1fa57] [0x1fa60 0x1fa6d] [0x1fa70 0x1fa7c]
   [0x1fa80 0x1fa8a] [0x1fa8e 0x1fac6] [0x1fac8 0x1fac8] [0x1facd 0x1fadc] [0x1fadf 0x1faea] [0x1faef 0x1faf8]
   [0x1fb00 0x1fb92] [0x1fb94 0x1fbef] [0x1fbfa 0x1fbfa]])



(def ^:private punct
  "Unicode's punctuation past ASCII (general categories P and S), as sorted
  ranges: first and last code point, a pair each."
  (let [ranges unicode-punct]
    (long-array (mapcat identity ranges))))

(defn punct-range? "Whether the code point is in a punctuation range, searched by halves."
  [^long code ^longs punct]
  (native ^:hold-gc [^long code ^longs punct]
          (loop [low 0 high (quot (alength punct) 2)]
            (if (< low high)
              (let [mid (quot (+ low high) 2)
                    first (aget punct (* 2 mid))
                    last (aget punct (+ 1 (* 2 mid)))]
                (cond
                  (< code first) (recur low mid)
                  (> code last) (recur (inc mid) high)
                  :else true))
              false))))

(defn punct?
  "Whether the code point is punctuation: ASCII's, or Unicode's P and S."
  [^long code]
  (if (< code 0x80)
    (is-ascii-punct code)
    (punct-range? code punct)))

(defn is-punct
  "Whether the character is punctuation: ASCII's, or Unicode's P and S."
  [ch]
  (punct? (int ch)))

(defn white-space?
  "Unicode's White_Space property, as Rust's `char::is_whitespace` reads it."
  [ch]
  (let [c (int ch)]
    (or (<= 9 c 13) (= c 0x20) (= c 0x85) (= c 0xa0) (= c 0x1680)
        (<= 0x2000 c 0x200a) (= c 0x2028) (= c 0x2029) (= c 0x202f) (= c 0x205f)
        (= c 0x3000))))

(defn is-whitespace
  "Unicode whitespace, as CommonMark has it: a space separator, a tab or a line
  ending, and none of the other controls."
  [ch]
  (let [c (int ch)]
    (or (case c (9 10 12 13) true false)
        (= c 0x20) (= c 0xa0) (= c 0x1680) (<= 0x2000 c 0x200a)
        (= c 0x2028) (= c 0x2029) (= c 0x202f) (= c 0x205f) (= c 0x3000))))

(defn alphabetic?
  "A letter, as a formula's word is counted: Unicode's letters and letter
  numbers (`Character/isAlphabetic`), and the combining marks that go with them,
  which is as close as the host comes to Unicode's `Alphabetic` property, Rust's
  `char::is_alphabetic`."
  [ch]
  (let [c (int ch)]
    (or (Character/isAlphabetic c)
        (let [type (Character/getType c)]
          (or (= Character/NON_SPACING_MARK type) (= Character/COMBINING_SPACING_MARK type))))))

(defn split-whitespace
  "`text` split where Rust's `str::split_whitespace` splits it: runs of
  White_Space code points, and nothing else."
  [^String text]
  (->> (partition-by white-space? text)
       (remove #(white-space? (first %)))
       (map #(apply str %))))

(defn is-wide-mark
  "Whether `ch` is a full-width or CJK punctuation mark, the full-width space, or
  one from `—` to `…`, the curly quotes among them, which Chinese and Japanese
  write too: a sentence there goes on with one right after an address. The npm
  package's `reBareLink` has the same marks."
  [ch]
  (let [c (int ch)]
    (or (<= 0x2014 c 0x2026) (<= 0x3000 c 0x3003) (<= 0x3008 c 0x3011)
        (<= 0x3014 c 0x301f) (<= 0xff01 c 0xff0f) (<= 0xff1a c 0xff20)
        (<= 0xff3b c 0xff40) (<= 0xff5b c 0xff65))))

(defn char-at
  "The character that starts at `at`: nil past the end, or on a byte that starts
  none."
  [^bytes text ^long at]
  (let [n (alength text)]
    (when (and (<= 0 at) (< at n))
      (let [first (bit-and 0xff (aget text at))]
        (cond
          (< first 0x80) (char first)
          :else
          (let [len (cond (<= 0xc0 first 0xdf) 2 (<= 0xe0 first 0xef) 3 :else 4)]
            (when (<= (+ at len) n)
              (loop [j 1 code (cond (== len 2) (bit-and first 0x1f)
                                    (== len 3) (bit-and first 0x0f)
                                    :else (bit-and first 0x07))]
                (if (< j len)
                  (let [b (aget text (+ at j))]
                    (when (== 0x80 (bit-and b 0xc0))
                      (recur (inc j) (bit-or (bit-shift-left code 6) (bit-and 0x3f b)))))
                  (char code))))))))))

(defn char-before
  "The character that ends right before `at`."
  [^bytes text ^long at]
  (when (and (pos? at) (<= at (alength text)))
    (loop [start (dec at)]
      (if (and (pos? start) (== 0x80 (bit-and (aget text start) 0xc0)))
        (recur (dec start))
        (char-at text start)))))

(def closing
  "Closing brackets, quotes and marks of a sentence: the npm package's
  `flanking.ts` has the same."
  ")]},:;!?’”»…、。，．：；！？）］｝〉》」』】〕〗〙〛｠｣")

(def opening
  "Opening brackets and quotes."
  "([{‘“«（［｛〈《「『【〔〖〘〚｟｢")

(def closing-set
  "The marks no phrase begins with, as a set."
  (set closing))

(def opening-set
  "The marks no phrase ends with, as a set."
  (set opening))

(defn is-unspaced
  "Whether `outer`, a letter of Chinese, Japanese or Korean, parts a phrase as a
  space does where the phrase begins or ends with the mark `inner`: these
  languages put no space around a bold phrase. Not at a mark of `never`: one no
  phrase begins with (`closing`), or none ends with (`opening`)."
  [outer inner never]
  (let [o (int outer)]
    (and (or (<= 0x1100 o 0x11ff) (<= 0x3005 o 0x9fff) (<= 0xac00 o 0xd7ff)
             (<= 0xf900 o 0xfaff) (<= 0xff66 o 0xffdc) (<= 0x20000 o 0x3ffff))
         (not (never inner)))))

;; ---- Scans ---------------------------------------------------------------

(defn find "Where `byte` is in `text`, from `from` on, or -1."
  ^long [^bytes text ^long from ^long byte]
  (native ^:hold-gc [^bytes text ^long from ^long byte]
          (let [n (alength text)]
            (if (>= from n)
              -1
              (loop [i from]
                (if (< i n)
                  (if (== (aget text i) byte)
                    i
                    (recur (inc i)))
                  -1))))))

(defn find-until "Where `byte` is in `text` from `from` on and before `to`, or -1."
  ^long [^bytes text ^long from ^long to ^long byte]
  (native ^:hold-gc [^bytes text ^long from ^long to ^long byte]
          (let [to (min to (alength text))]
            (if (>= from to)
              -1
              (loop [i from]
                (if (< i to)
                  (if (== (aget text i) byte)
                    i
                    (recur (inc i)))
                  -1))))))

(defn line-end "Where the line that holds `text[from]` ends: at its `\\n` or `\\r`, or -1."
  ^long [^bytes text ^long from]
  (native ^:hold-gc [^bytes text ^long from]
          (let [n (alength text)]
            (loop [i from]
              (if (< i n)
                (let [c (aget text i)]
                  (if (or (== c 10) (== c 13))
                    i
                    (recur (inc i))))
                -1)))))

(defn pack
  "Two offsets as one long, each one more than itself so that -1 is 0."
  ^long [^long a ^long b]
  (+ (inc a) (* (inc b) 4294967296)))

(defn unpack
  "^longs `[a b]` from `pack`."
  [^long packed]
  [(dec (rem packed 4294967296)) (dec (quot packed 4294967296))])

(defn lo
  "The first of the two offsets `pack` holds."
  ^long [^long packed]
  (dec (rem packed 4294967296)))

(defn hi
  "The second of the two offsets `pack` holds."
  ^long [^long packed]
  (dec (quot packed 4294967296)))

(defn line-end-and "Where that line ends, and where `byte` first is on it, packed by `pack`: the
  two in one pass, for a line that would be looked through for `byte` anyway."
  ^long [^bytes text ^long from ^long byte]
  (native ^:hold-gc [^bytes text ^long from ^long byte]
          (let [n (alength text)]
            (loop [i from]
              (if (< i n)
                (let [c (aget text i)]
                  (if (== c byte)
                    (let [end (loop [j (inc i)]
                                (if (< j n)
                                  (let [d (aget text j)]
                                    (if (or (== d 10) (== d 13))
                                      j
                                      (recur (inc j))))
                                  -1))]
                      (bit-or (inc end) (bit-shift-left (inc i) 32)))
                    (if (or (== c 10) (== c 13))
                      (bit-or (inc i) 0)
                      (recur (inc i)))))
                (bit-or 0 0))))))

(defn- stop-table
  "^longs saying, for each byte, whether the inline pass stops at it."
  [marks]
  (let [table (long-array 256)]
    (doseq [b marks]
      (aset table (int b) 1))
    table))

(def ^:private plain-table (stop-table "\n\\`*_[]!<&"))
(def ^:private github-table (stop-table "\n\\`*_[]!<&~:w"))
(def ^:private math-table (stop-table "\n\\`*_[]!<&~:w$"))
(def ^:private widgets-table (stop-table "\n\\`*_[]!<&~:w${"))

(def stop-tables
  "The bytes the inline pass stops at, by what it reads beyond CommonMark."
  {:commonmark plain-table :github github-table :math math-table :widgets widgets-table})

(defn stop "Where the inline pass stops next, from `from` on: at a byte that can mean
  something there, or -1. A `w` starts `www.`, a colon ends a scheme before
  `//`, a `!` opens an image before its `[`: each is asked by what stands after
  it; every other stop is asked by its reader."
  ^long [^bytes text ^long from ^longs table]
  (native ^:hold-gc [^bytes text ^long from ^longs table]
          (let [n (alength text)]
            (loop [i from]
              (if (< i n)
                (let [c (aget text i)]
                  (if (zero? (aget table (bit-and c 0xff)))
                    (recur (inc i))
                    (let [wants (if (== c 119) 119 (if (== c 58) 47 (if (== c 33) 91 0)))]
                      (if (or (zero? wants)
                              (and (< (inc i) n) (== (aget text (inc i)) wants)))
                        i
                        (recur (inc i))))))
                -1)))))

(defn stop-until "Where the inline pass stops next in `text` from `from` before `to`:
  a byte that can mean something there, or -1."
  ^long [^bytes text ^long from ^long to ^longs table]
  (native ^:hold-gc [^bytes text ^long from ^long to ^longs table]
          (loop [i from]
            (if (< i to)
              (let [c (aget text i)]
                (if (zero? (aget table (bit-and c 0xff)))
                  (recur (inc i))
                  (let [wants (if (== c 119) 119 (if (== c 58) 47 (if (== c 33) 91 0)))]
                    (if (or (zero? wants)
                            (and (< (inc i) to) (== (aget text (inc i)) wants)))
                      i
                      (recur (inc i))))))
              -1))))

(defn trimmed "`text` without the spaces, tabs and line endings at its two ends: where it
  starts and ends, packed by `pack`."
  ^long [^bytes text ^long start ^long end]
  (native ^:hold-gc [^bytes text ^long start ^long end]
          (let [start (loop [i start]
                        (if (and (< i end)
                                 (let [c (aget text i)]
                                   (or (== c 32) (== c 9) (== c 10) (== c 13) (== c 0x0b) (== c 0x0c))))
                          (recur (inc i))
                          i))
                end (loop [i end]
                      (if (and (> i start)
                               (let [c (aget text (dec i))]
                                 (or (== c 32) (== c 9) (== c 10) (== c 13) (== c 0x0b) (== c 0x0c))))
                        (recur (dec i))
                        i))]
            (bit-or (inc start) (bit-shift-left (inc end) 32)))))

(defn fill-longs "Every slot of `arr` set to `value`: a native loop is far cheaper than
  `Arrays/fill` on jolt."
  [^longs arr ^long value]
  (native ^:hold-gc [^longs arr ^long value]
          (let [n (alength arr)]
            (loop [i 0]
              (if (< i n)
                (do (aset arr i value) (recur (inc i)))
                nil)))))

(defn all-space? "Whether every byte of `text` from `start` to `end` is a space or a tab."
  [^bytes text ^long start ^long end]
  (native ^:hold-gc [^bytes text ^long start ^long end]
          (let [end (min end (alength text))]
            (loop [i start]
              (if (< i end)
                (let [c (aget text i)]
                  (if (or (== c 32) (== c 9))
                    (recur (inc i))
                    false))
                true)))))

(defn all-blank? "Whether every byte of `text` from `start` to `end` is a blank: a space, a tab or
  a line ending."
  [^bytes text ^long start ^long end]
  (native ^:hold-gc [^bytes text ^long start ^long end]
          (let [end (min end (alength text))]
            (loop [i start]
              (if (< i end)
                (let [c (aget text i)]
                  (if (or (== c 32) (== c 9) (== c 10) (== c 13) (== c 11) (== c 12))
                    (recur (inc i))
                    false))
                true)))))

(defn any-nonblank? "Whether `text` from `start` to `end` holds a byte that is no blank."
  [^bytes text ^long start ^long end]
  (native ^:hold-gc [^bytes text ^long start ^long end]
          (let [end (min end (alength text))]
            (loop [i start]
              (if (< i end)
                (let [c (aget text i)]
                  (if (or (== c 32) (== c 9) (== c 10) (== c 13) (== c 11) (== c 12))
                    (recur (inc i))
                    true))
                false)))))

(defn any-not-space-newline? "Whether `text` from `start` to `end` holds a byte that is neither a space nor a
  line feed."
  [^bytes text ^long start ^long end]
  (native ^:hold-gc [^bytes text ^long start ^long end]
          (let [end (min end (alength text))]
            (loop [i start]
              (if (< i end)
                (let [c (aget text i)]
                  (if (or (== c 32) (== c 10)) (recur (inc i)) true))
                false)))))

(defn all-dashes? "Whether every byte of `text` from `start` to `end` is a `-`."
  [^bytes text ^long start ^long end]
  (native ^:hold-gc [^bytes text ^long start ^long end]
          (let [end (min end (alength text))]
            (loop [i start]
              (if (< i end)
                (if (== 45 (aget text i)) (recur (inc i)) false)
                true)))))

(defn delimiter-shaped? "Whether every byte of `text` from `start` to `end` is a `-`, `:` or `|`, or is a
  space or tab: a table's delimiter row's shape."
  [^bytes text ^long start ^long end]
  (native ^:hold-gc [^bytes text ^long start ^long end]
          (let [end (min end (alength text))]
            (loop [i start]
              (if (< i end)
                (let [c (aget text i)]
                  (if (or (== c 45) (== c 58) (== c 124) (== c 32) (== c 9))
                    (recur (inc i))
                    false))
                true)))))

(defn any-formatting? "Whether `text` from `start` to `end` holds a mark that makes a line formatting
  rather than a plain title: `*`, `_`, a backtick, `[`, `<` or `~`."
  [^bytes text ^long start ^long end]
  (native ^:hold-gc [^bytes text ^long start ^long end]
          (let [end (min end (alength text))]
            (loop [i start]
              (if (< i end)
                (let [c (aget text i)]
                  (if (or (== c 42) (== c 95) (== c 96) (== c 91) (== c 60) (== c 126))
                    true
                    (recur (inc i))))
                false)))))

(def closing-codes
  "The marks no phrase begins with, as code points."
  (long-array (map int closing)))

(def opening-codes
  "The marks no phrase ends with, as code points."
  (long-array (map int opening)))

(defnative char-code-at
  "The code point of the character starting at `at`, or 10 (a newline) past the
  end or on a byte that starts none."
  [text at n]
  (if (or (< at 0) (>= at n))
    10
    (let [first (bit-and (aget text at) 0xff)]
      (if (< first 0x80)
        first
        (let [len (if (<= 0xc0 first 0xdf) 2 (if (<= 0xe0 first 0xef) 3 4))]
          (if (> (+ at len) n)
            10
            (loop [j 1 code (if (== len 2)
                              (bit-and first 0x1f)
                              (if (== len 3) (bit-and first 0x0f) (bit-and first 0x07)))]
              (if (< j len)
                (let [b (aget text (+ at j))]
                  (if (== 0x80 (bit-and b 0xc0))
                    (recur (inc j) (bit-or (bit-shift-left code 6) (bit-and b 0x3f)))
                    10))
                code))))))))

(defnative char-code-before
  "The code point of the character ending right before `at`, or 10 (a newline)
  at 0."
  [text at]
  (if (== at 0)
    10
    (let [s (loop [i (dec at)]
              (if (and (> i 0) (== 0x80 (bit-and (aget text i) 0xc0)))
                (recur (dec i))
                i))]
      (char-code-at text s (alength text)))))

(defnative whitespace-code?
  "Unicode whitespace as CommonMark has it: a space separator, a tab or a line
  ending, and none of the other controls."
  [c]
  (if (or (== c 9) (== c 10) (== c 12) (== c 13) (== c 0x20) (== c 0xa0)
          (== c 0x1680) (and (>= c 0x2000) (<= c 0x200a)) (== c 0x2028)
          (== c 0x2029) (== c 0x202f) (== c 0x205f) (== c 0x3000))
    true
    false))

(defnative punct-code?
  "Whether the code point is punctuation: ASCII's, or Unicode's P and S, searched
  by halves."
  [c punct-table]
  (if (< c 0x80)
    (if (or (and (>= c 33) (<= c 47)) (and (>= c 58) (<= c 64))
            (and (>= c 91) (<= c 96)) (and (>= c 123) (<= c 126)))
      true
      false)
    (loop [low 0 high (quot (alength punct-table) 2)]
      (if (< low high)
        (let [mid (quot (+ low high) 2)
              first (aget punct-table (* 2 mid))
              last (aget punct-table (+ 1 (* 2 mid)))]
          (if (< c first)
            (recur low mid)
            (if (> c last)
              (recur (inc mid) high)
              true)))
        false))))

(defnative cjk-code?
  "Whether the code point is a letter of Chinese, Japanese or Korean."
  [c]
  (if (or (and (>= c 0x1100) (<= c 0x11ff)) (and (>= c 0x3005) (<= c 0x9fff))
          (and (>= c 0xac00) (<= c 0xd7ff)) (and (>= c 0xf900) (<= c 0xfaff))
          (and (>= c 0xff66) (<= c 0xffdc)) (and (>= c 0x20000) (<= c 0x3ffff)))
    true
    false))

(defnative in-codes?
  [c codes]
  (loop [i 0]
    (if (< i (alength codes))
      (if (== c (aget codes i)) true (recur (inc i)))
      false)))

(defnative wide-mark-code?
  "Whether the code point is a full-width or CJK punctuation mark, the full-width
  space, or one from `—` to `…`."
  [c]
  (if (or (and (>= c 0x2014) (<= c 0x2026)) (and (>= c 0x3000) (<= c 0x3003))
          (and (>= c 0x3008) (<= c 0x3011)) (and (>= c 0x3014) (<= c 0x301f))
          (and (>= c 0xff01) (<= c 0xff0f)) (and (>= c 0xff1a) (<= c 0xff20))
          (and (>= c 0xff3b) (<= c 0xff40)) (and (>= c 0xff5b) (<= c 0xff65)))
    true
    false))

(defnative blank-byte? [c]
  (if (or (== c 32) (== c 9) (== c 10) (== c 13) (== c 11) (== c 12)) true false))

(defnative ascii-alnum? [c]
  (if (or (and (>= c 48) (<= c 57)) (and (>= c 65) (<= c 90)) (and (>= c 97) (<= c 122)))
    true
    false))

(defnative brackets-balance
  "How many more `)` than `(` `text` from `from` to `to` holds."
  [text from to]
  (loop [i from balance 0]
    (if (< i to)
      (let [c (aget text i)]
        (recur (inc i) (if (== c 41) (inc balance) (if (== c 40) (dec balance) balance))))
      balance)))

(defn address-end "Where a bare address that starts at `at` ends, its `prefix` bytes (a scheme)
  counted: at a blank or a `<`, or at a wide mark when it is ASCII so far, its
  trailing punctuation left out. A `)` is left out while the address closes more
  brackets than it opens. The brackets are counted once, when a `)` first ends
  it, and the count kept as the end moves back: a long run of them stays linear,
  and an address with none is never counted."
  ^long [^bytes text ^long at ^long prefix]
  (native ^:hold-gc [^bytes text ^long at ^long prefix]
          (let [n (alength text)
                run-ascii (loop [i (+ at prefix)]
                            (if (< i n)
                              (let [c (aget text i)]
                                (if (and (>= c 0) (not (blank-byte? c)) (not (== c 60)))
                                  (recur (inc i))
                                  i))
                              i))
                end1 (if (wide-mark-code? (char-code-at text run-ascii n))
                       run-ascii
                       (loop [i run-ascii]
                         (if (< i n)
                           (let [c (aget text i)]
                             (if (and (not (blank-byte? c)) (not (== c 60)))
                               (recur (inc i))
                               i))
                           i)))]
            (loop [end end1 have false unopened 0]
              (let [last (bit-and (aget text (dec end)) 0xff)
                    have2 (if (and (== last 41) (not have)) true have)
                    unopened2 (if (and (== last 41) (not have))
                                (brackets-balance text at end)
                                unopened)
                    trails (if (== last 41)
                             (> unopened2 0)
                             (if (or (== last 63) (== last 33) (== last 46) (== last 44)
                                     (== last 58) (== last 42) (== last 95) (== last 126)
                                     (== last 39) (== last 34) (== last 59))
                               true false))
                    amp (if (== last 59)
                          (loop [i (dec end)]
                            (if (< i at)
                              -1
                              (let [c (bit-and (aget text i) 0xff)]
                                (if (and (not (ascii-alnum? c)) (not (== c 59)))
                                  i
                                  (recur (dec i))))))
                          -1)
                    reference (and (>= amp 0)
                                   (== (bit-and (aget text amp) 0xff) 38)
                                   (> (- end at) (+ (- amp at) 2)))]
                (if reference
                  (let [cut (loop [i (dec end)]
                              (if (and (> i at) (not (== 38 (bit-and (aget text i) 0xff))))
                                (recur (dec i))
                                i))]
                    (recur cut have2 (if have2 (- unopened2 (brackets-balance text cut end)) unopened2)))
                  (if (or (not trails) (<= end (+ at prefix)))
                    end
                    (recur (dec end) have2 (if (and (== last 41) have2) (dec unopened2) unopened2)))))))))

(defn classify-delims
  "The run of `mark` at `start` classified by the emphasis rules: its length in
  the low 24 bits; whether it can open (bit 24), close (bit 25), and is a
  delimiter at all (bit 26: a run that marks nothing, or a tilde run longer than
  two, is text)."
  ^long [^bytes text ^long start ^long mark]
  (native ^:hold-gc [^bytes text ^long start ^long mark ^longs punct ^longs closing-codes ^longs opening-codes]
          (let [n (alength text)
                count (loop [e start]
                        (if (and (< e n) (== (aget text e) mark))
                          (recur (inc e))
                          (- e start)))
                end (+ start count)
                before-raw (if (== start 0) 10 (bit-and (aget text (dec start)) 0xff))
                after-raw (if (< end n) (bit-and (aget text end) 0xff) 10)]
            (if (and (< before-raw 0x80) (< after-raw 0x80))
              (let [before before-raw
                    after after-raw
                    space-before (or (== before 9) (== before 10) (== before 12)
                                     (== before 13) (== before 32))
                    space-after (or (== after 9) (== after 10) (== after 12)
                                    (== after 13) (== after 32))
                    punct-before (or (<= 33 before 47) (<= 58 before 64)
                                     (<= 91 before 96) (<= 123 before 126))
                    punct-after (or (<= 33 after 47) (<= 58 after 64)
                                    (<= 91 after 96) (<= 123 after 126))
                    word (or (== mark 95) (and (== mark 126) (== count 1)))
                    left (and (not space-after)
                              (or (not punct-after) space-before punct-before))
                    right (and (not space-before)
                               (or (not punct-before) space-after punct-after))
                    opens (if word (and left (or (not right) punct-before)) left)
                    closes (if word (and right (or (not left) punct-after)) right)
                    delim (and (or opens closes) (not (and (== mark 126) (> count 2))))]
                (bit-or count
                        (bit-shift-left (if opens 1 0) 24)
                        (bit-shift-left (if closes 1 0) 25)
                        (bit-shift-left (if delim 1 0) 26)))
              (let [before (char-code-before text start)
                    after (char-code-at text end n)
                    space-before (whitespace-code? before)
                    space-after (whitespace-code? after)
                    punct-before (punct-code? before punct)
                    punct-after (punct-code? after punct)
                    word (or (== mark 95) (and (== mark 126) (== count 1)))
                    parted-before (or punct-before
                                      (and (not word) (cjk-code? before)
                                           (not (in-codes? after closing-codes))))
                    parted-after (or punct-after
                                     (and (not word) (cjk-code? after)
                                          (not (in-codes? before opening-codes))))
                    left (and (not space-after) (or (not punct-after) space-before parted-before))
                    right (and (not space-before) (or (not punct-before) space-after parted-after))
                    opens (if word (and left (or (not right) punct-before)) left)
                    closes (if word (and right (or (not left) punct-after)) right)
                    delim (and (or opens closes) (not (and (== mark 126) (> count 2))))]
                (bit-or count
                        (bit-shift-left (if opens 1 0) 24)
                        (bit-shift-left (if closes 1 0) 25)
                        (bit-shift-left (if delim 1 0) 26)))))))


(defn line-rule? "Whether the line `text` from `start` to `end` is a thematic break: three or
  more of its first byte (a mark), and nothing else but spaces and tabs."
  ^long [^bytes text ^long start ^long end]
  (native ^:hold-gc [^bytes text ^long start ^long end]
          (if (>= start end)
            0
            (let [mark (aget text start)]
              (loop [i start n 0]
                (if (< i end)
                  (let [c (aget text i)]
                    (if (== c mark)
                      (recur (inc i) (inc n))
                      (if (or (== c 32) (== c 9))
                        (recur (inc i) n)
                        0)))
                  (if (>= n 3) 1 0)))))))

(defn has-label-colon? "Whether `text` from `from` to `to` holds a `]` right before a `:`."
  [^bytes text ^long from ^long to]
  (native ^:hold-gc [^bytes text ^long from ^long to]
          (let [to (min to (alength text))]
            (loop [i (inc from)]
              (if (< (inc i) to)
                (if (and (== (aget text i) 93) (== (aget text (inc i)) 58))
                  true
                  (recur (inc i)))
                false)))))

(defn run-at "How many of `mark` there are at `at`."
  ^long [^bytes text ^long at ^long mark]
  (native ^:hold-gc [^bytes text ^long at ^long mark]
          (let [n (alength text)]
            (loop [i at]
              (if (and (< i n) (== (aget text i) mark))
                (recur (inc i))
                (- i at))))))

(defn starts-with? "Whether `text` holds `mark` (a byte array) at `at`."
  [^bytes text ^long at ^bytes mark]
  (native ^:hold-gc [^bytes text ^long at ^bytes mark]
          (let [n (alength mark)]
            (if (or (< at 0) (> (+ at n) (alength text)))
              false
              (loop [j 0]
                (if (< j n)
                  (if (== (aget text (+ at j)) (aget mark j))
                    (recur (inc j))
                    false)
                  true))))))

(defn find-run "Where the next run of exactly `run` bytes of `mark` is in `text`, from `from`
  on, or -1: each shorter or longer run is remembered in `last`, so no run of a
  length is searched twice."
  ^long [^bytes text ^long from ^long mark ^long run ^longs last]
  (native ^:hold-gc [^bytes text ^long from ^long mark ^long run ^longs last]
          (let [n (alength text)]
            (loop [i from]
              (if (< i n)
                (if (== (aget text i) mark)
                  (let [e (loop [e i]
                            (if (and (< e n) (== (aget text e) mark))
                              (recur (inc e))
                              e))
                        len (- e i)]
                    (if (== len run)
                      i
                      (do (when (< len 80)
                            (aset last len i))
                          (recur e))))
                  (recur (inc i)))
                -1)))))

(defn byte-of
  "The byte at `at`, or 0 past the end: a NUL in the text itself is no marker of
  any block, so it reads as the text it is."
  [^bytes text ^long at]
  (if (< at (alength text)) (aget text at) 0))
