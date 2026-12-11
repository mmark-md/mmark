{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Bench.Utils
  ( -- * Inputs
    blocks,
    inlines,
    failures,
    everything,

    -- * Documents
    document,
    rendered,
    topBlocks,
    nestedBlocks,
    allInlines,

    -- * Benchmarks
    repeated,
    parsing,
  )
where

import Control.DeepSeq (NFData)
import Control.Foldl qualified as L
import Data.Foldable (toList)
import Data.List.NonEmpty qualified as NE
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Lucid qualified
import Lynceus
import Text.Megaparsec (errorBundlePretty)

import Text.MMark (MMark)
import Text.MMark qualified as MMark
import Text.MMark.Trans (Block (..), Bni, Inline (..))

-- | Documents that consist of blocks of one kind in every variant that the
-- parser tells apart, by name.
blocks :: [(String, Text)]
blocks =
  [ ( "thematic break",
      "***\n\n- - -\n\n___\n\n * * *\n\n--\n\n*-*\n"
    ),
    ( "ATX heading",
      "# One\n\n## Two ##\n\n### Three #\n\n#### Four\n\n##### Five\n\n\
      \###### Six\n\n# Trailing#\n\n# #\n\n#\tTab\n"
    ),
    ( "fenced code block",
      "```\ncode\n```\n\n~~~ haskell\nmain = pure ()\n~~~\n\n\
      \````md info\n```\nnested\n```\n`````  \n\n\
      \```hs&amp;x\\_&#35; \n```\n\n\
      \```   \nno info\n```\n\n~~~a`b\n~~~\n\n\
      \  ```\n  indented\n    more\n  ```\n\n  ```\n\t\ttab\n  ```\n\n\
      \```\nlast line\n```"
    ),
    ( "indented code block",
      ">     quoted code\nnot quoted\n\n\
      \    one\n    two\n\n    three\n\n\tfour\n\nafter\n\n\
      \- item\n\n      code in item\n\nafter\n\n    code at the end"
    ),
    ( "blockquote",
      "> one\n> two\n\n> > nested\n> > quote\n\n> lazy\ncontinuation\n\n\
      \>\ttab\n\n   > indented\n\n> # heading\n> - item\n\n\
      \>\n> after empty marker\n\n> one\n>no space\n"
    ),
    ( "table",
      "| Default | Left | Right | Center |\n\
      \| ------- | :--- | ----: | :----: |\n\
      \| a | b | c | d |\n\
      \| `x | y` | e \\| f | g | h |\n\n\
      \a | b\n--- | ---\nc | d\n\na | b\n --- | ---\nc | d\n\n\
      \a |\n--- |\nb |\n\n\
      \| a |\n| --- |\n| b |\n\n\
      \> | a | b |\n> | --- | --- |\n> | c | d |\n"
    ),
    ( "unordered list",
      "- one\n- two\n\n+ three\n\n* four\n  continued\n\n\
      \- tight\n  - nested\n- items\n\n- loose\n\n- items\n\n\
      \para\n\n-\n  empty first line\n\npara\n\n- a\n-\n- c\n\n\
      \para\n\n- a\n  1. b\n- c\n\npara\n\n-     indented code\n\n\
      \para\n\n-\n\n  foo\n\npara\n\n- a\n- "
    ),
    ( "ordered list",
      "1. one\n2. two\n\npara\n\n3) three\n4) four\n\npara\n\n\
      \7. start\n8. seven\n\npara\n\n\
      \1. nested\n   1. inner\n   2. inner\n2. outer\n\npara\n\n\
      \1. a\n2.\n3. c\n\npara\n\n1.\n\n   foo\n\npara\n\n1. a\n   b"
    ),
    ( "nested list",
      "- a\n  - b\n- c\n\npara\n\n- a\n  - b\n    - c\n      - d"
    ),
    ( "reference definition",
      "[a]: /url \"t\\\"i&#35;&amp;\"\n\
      \[b]: <http://example.org/b> \"title\"\n\
      \[c]: /url 'title'\n[d]: /url (title)\n\
      \[e]:\n  /url\n  \"title on next line\"\n[f]: /url\n  'title'\n\
      \[g]: /url \n  \"title\"\n\n[a] [b] [c] [d] [e] [f] [g]\n\n[h]: /url"
    ),
    ( "paragraph",
      "one\ntwo  \nthree\n# broken by heading\nfour\n***\nfive\n\
      \```\ncode\n```\nsix\n- item\n\nseven\n1. item\n\neight\n> quote\n\n\
      \last"
    ),
    ( "YAML block",
      "---\ntitle: Hello\ntags: [a, b]\nnested:\n  key: value\n---\n\n\
      \Text.\n"
    ),
    ("YAML block to the end", "---   \ntitle: Hello\n"),
    ( "line endings",
      "one\r\ntwo\r\n\r\n# three\r\n\r\n- four\r\n\r\nfive\rsix\r"
    )
  ]

-- | Paragraphs that consist of inlines of one kind in every variant that
-- the parser tells apart, by name.
inlines :: [(String, Text)]
inlines =
  [ ( "plain",
      "The quick brown fox jumps over the lazy dog, while 42 sheep (and \
      \a goat) watch: \"what's next?\"; nobody knows.\n"
    ),
    ( "Unicode",
      "Съешь же ещё этих мягких французских булок, да выпей чаю. \
      \色は匂へど 散りぬるを 🦊\n"
    ),
    ( "emphasis",
      "*a* _b_ **c** __d__ ***e*** *f **g** h* **i *j* k** ***l** m* \
      \***n* o** *p**q**r* a*b*c **s**t *a~~b~~c* **foo *bar***baz *a*\\!\
      \ a_*b*_ c\n"
    ),
    ( "strikeout, subscript, superscript",
      "~~a~~ ~b~ ^c^ ~~~d~~~ ^^e^^ *~f~*\n"
    ),
    ("intraword underscores", "snake_case_name foo__bar_baz a_b_c `c`_d\n"),
    ( "code span",
      "`a` ``b ` c`` ` padded ` `multi\nline` `` ` `` ```foo`bar```\n"
    ),
    ( "inline link",
      "[text](/url) [t](/url \"title\") \
      \[t](<http://example.org/a> 'title') [t](/url (title)) [*em*](/url) \
      \[t]( /url ) [a*b*c](/u) [a < b](/u) [*a*<b](/u)\n"
    ),
    ( "reference link",
      "[full][ref] [collapsed][] [shortcut] [Case  Insensitive]\n\n\
      \[ref]: /url\n[collapsed]: /url\n[shortcut]: /url\n\
      \[case insensitive]: /url\n"
    ),
    ( "image",
      "![alt](/img.png) ![](/img.png \"title\") ![*alt* `c`][img] \
      \[![img](/i.png)](/url)\n\n[img]: /url\n"
    ),
    ( "autolink",
      "<https://example.org> <user@example.org> \
      \<mailto:user@example.org> <a> a < b\n"
    ),
    ("hard line break", "a\\\nb\\\n  c\n"),
    ("escape", "\\* \\_ \\\\ \\[ \\a \\\n"),
    ( "entity",
      "&amp; &copy; &#35; &#x22; &#X22; & alone &nbsp;x \
      \&CounterClockwiseContourIntegral;\n"
    ),
    ("special characters", "a ! b < c & d\n\n! e\n\n< f\n")
  ]

-- | Documents that the parser rejects, by the error that they cause.
failures :: [(String, Text)]
failures =
  [ ("YAML syntax", "---\nfoo: [\n---\n"),
    ("YAML unknown alias", "---\na: *x\n---\n"),
    ("YAML non-string key", "---\n? [a]\n: b\n---\n"),
    ("YAML non-string key alias", "---\nx: &a [1]\n*a : 2\n---\n"),
    ("YAML multiple documents", "---\na: 1\n--- b\n---\n"),
    ("YAML without context", "---\na: b: c\n---\n"),
    ("YAML tab", "---\n\t- a\n---\n"),
    ("non-flanking delimiter run", "a * b\n"),
    ("unmatched closing delimiter run", "a* b\n"),
    ("non-flanking closing delimiter run", "*a * b*\n"),
    ("list start index too big", "1234567890. a\n"),
    ("list index out of order", "1. a\n3. b\n"),
    ("duplicate reference definition", "[a]: /x\n[a]: /y\n"),
    ("missing reference", "[foo]\n"),
    ("missing reference, one suggestion", "[foo]\n\n[fob]: /x\n"),
    ( "missing reference, two suggestions",
      "[foo]\n\n[fob]: /x\n[foe]: /y\n"
    ),
    ( "missing reference, three suggestions",
      "[foo]\n\n[fob]: /x\n[foe]: /y\n[fot]: /z\n"
    ),
    ("missing collapsed reference", "[a][]\n"),
    ("invalid numeric character", "&#0; &#99999999;\n"),
    ("unknown entity", "&foo;\n"),
    ("empty heading", "#\n"),
    ("too many hashes", "####### Seven\n"),
    ("unclosed fence", "```\nunclosed\n"),
    ("table", "| a | b |\n| --- | --- |\n| c | d | e\n| f | g |\n"),
    ("table at the end", "| a | b |\n| --- | --- |\n| c"),
    ("reference definition URI", "[a]: <bad\n"),
    ("reference definition title", "[a]: /url \"title\" junk\n"),
    ("unclosed emphasis", "*a\n"),
    ("link in link", "[link [inner](/x)](/y)\n"),
    ("image in image", "![a ![b](/x)](/y)\n"),
    ("empty link text", "[](/url)\n"),
    ("unclosed link", "a [\n"),
    ("empty destination", "[a]()\n"),
    ("unclosed destination", "[a](/url\n"),
    ("invalid destination", "[a](a{b)\n"),
    ("destination", "[a](%)\n"),
    ("missing image reference", "![missing]\n"),
    ("empty image", "![]\n"),
    ("unclosed title", "[a](/url \"unclosed)\n"),
    ("several", "one *two\n\n- three *four\n\n> five *six\n")
  ]

-- | A document that contains every block and inline of the inputs above.
everything :: Text
everything =
  T.intercalate "\n\n" $
    "---\ntitle: Everything\n---"
      : [s | (name, s) <- blocks, take 4 name /= "YAML"]
        <> (snd <$> inlines)

-- | Parse a document that the parser accepts.
document :: Text -> MMark
document s =
  case MMark.parse "" s of
    Left bundle -> error ("the parser fails:\n" <> errorBundlePretty bundle)
    Right x -> x

-- | Render a document as HTML with the given extension.
rendered :: MMark.RenderExtension -> MMark -> TL.Text
rendered ext = Lucid.renderText . MMark.render ext

-- | The top-level blocks of a document.
topBlocks :: MMark -> [Bni]
topBlocks = MMark.runScanner L.list

-- | The blocks of a document at every level of nesting.
nestedBlocks :: MMark -> [Bni]
nestedBlocks = concatMap go . topBlocks
  where
    go x = x : concatMap go (children x)
    children = \case
      Blockquote _ xs -> xs
      OrderedList _ _ xs -> concat xs
      UnorderedList _ xs -> concat xs
      _ -> []

-- | The inlines of a document at every level of nesting.
allInlines :: MMark -> [Inline]
allInlines =
  concatMap go . concatMap (concatMap NE.toList . toList) . topBlocks
  where
    go x = x : concatMap go (children x)
    children = \case
      Emphasis _ xs -> NE.toList xs
      Strong _ xs -> NE.toList xs
      Strikeout _ xs -> NE.toList xs
      Subscript _ xs -> NE.toList xs
      Superscript _ xs -> NE.toList xs
      Link _ xs _ _ -> NE.toList xs
      Image _ xs _ _ -> NE.toList xs
      _ -> []

-- | Measure 'MMark.parse' on copies of a document that it accepts.
parsing :: String -> Text -> Bench
parsing name = repeated name 100 (MMark.parse "")

-- | Measure a function on the given number of copies of an argument.
repeated :: NFData b => String -> Int -> (a -> b) -> a -> Bench
repeated name n f = bench name . nf (fmap f) . replicate n
