#set text(font: "Times New Roman")
#show math.equation: set text(font: "Times New Roman")

#align(center)[
  #title("A computer program to recognize iambic pentameter")
  CLASS 2627 | Will Bradley | 19 December, 2026
]

Our class used the 2017 translation of the _Odyssey_ by Emily Wilson. Like most other English poetry, it is in iambic pentameter, and it is unrhymed (blank verse). While reading the Wikipedia article about the topic, I found a section on "Theories of iambic pentameter." This took me to the page on _generative metrics_, which are attempts to make rigorous the difference between poetry in iambic pentameter and poetry in a different meter, or free verse, or prose. I implemented a computer program to do _scansion_— analysis of which syllables in a work of poetry are stressed— and classify lines of text according the earliest theory in generative metrics due to Halle and Keyser. I experimented with running it on samples from Shakespeare, examples from the Halle and Keyser paper, prose, and Wilson's translation. It classifies almost all of Wilson's first chapter as iambic pentameter.

When reading Wilson's book or listening to it being read aloud in class, I would often notice that not every line could be expressed as exactly five _iambs_, in which an unstressed syllable is followed by a stressed one. For example, in Wilson's first chapter,
#align(center)[(1.11) #h(1em) Find the beginning. All the other Greeks]
does not conform to this metrical pattern unless extra stress is put on the second word, "the," compared to "find." This is rather awkward, and when reading it one is likely to instead invert the iambic pattern in first foot and have a heavy emphasis on "find" and no emphasis on "the." (This is called a _trochee_.) It is helpful to denote with boldface font the syllables on which greater stress should occur:
#let acc(text) = strong(text)
#align(center)[#acc[Find] the be#acc[ginn]ing. #acc[All] the #acc[oth]er #acc[Greeks]]
// Some lines have one or two additional, unstressed syllables at the end:
// #align(center)[(1.26) #math.thick #acc[There] sat the #acc[god], de#acc[light]ing #acc[in] his #acc[ban]quet.]
Some lines have one or two additional, unstressed syllables at the end, or have only nine syllables.
Of course, there are also many lines like the following that fit exactly in five iambs:
#align(center)[(21.378) #h(1em)  At #acc[that], the #acc[suit]ors #acc[all] be#acc[gan] to #acc[laugh]\;]
When and to what degree does Wilson stray from the verse? Are there simple rules that match our intuitive understanding of what counts as iambic pentameter?

To (partially) answer these questions, I have written a computer program that implements the earliest theory of generative metrics, by Halle and Keyser (1972). In its simplest form, the theory classifies lines by the positions of their _stress maxima_, each of which is a stressed syllable that has an unstressed syllable on either side.#footnote[According to the theory as written, the three syllables that create a stress maximum must all be in the same _syntactic constituent_ (to my understanding, a phrase, clause, or other major syntactic grouping). This is hard to precisely analyze by computer because of the ambiguity of English grammar, so I ignore it in my program, except for at line boundaries. I planned to use punctuation to approximate the syntactic constituents but ran out of time to implement that feature. On the examples presented here I will do so, however (by hand).] It expects any line in iambic pentameter to have stress maxima only where we would naturally expect a stressed syllable, i.e. the second syllable in each iamb. Any lines that violate this condition are ruled out and classified as _unmetrical_. This more relaxed condition allows all lines that fit exactly into five iambs, while also allowing some variation in the rhythm (e.g. the aforementioned trochaic substitution) that is common in poetry, and that any good theory should not filter out. Halle and Keyser's theory also makes accomodations for lines that omit the initial unstressed syllable or add one or two unstressed syllables at the end.

Specifically, the stresses in a line of verse are compared to the sequence of abstract symbols below. While in the simplest case S exactly corresponds to stressed syllables and W and w to weak (unstressed) syllables, they should not be viewed as anything other than abstract _positions_ that are meaningless by themselves (and may not even correspond to individual syllables, as we shall soon see).
#align(center)[(W) S W S W S W S W S (w) (w)]
The Halle-Keyser theory says that a line is metrical if and only if there exists an assignment of its syllables, after some optional elision of consecutive vowels and sonorant consonants (defined later), to the abstract positions so that the stress maxima of the line occur only in S positions; i.e., there are no stress maxima in W or w positions. The three symbols in parentheses are each optional, and this encodes our understanding that some metrical lines may have 9, 11, or 12 syllables. The lowercase w positions at the end, if present, must correspond exactly to single, unstressed syllables. That is the extent of the theory for answering the question, "is this line metrical?"

Before illustrating the possibility of elision of sonorant phones, I provide a couple simple examples.

#let n = 12
// Stress maximum
#let sm(syll, bold: true, bad: false) = {
  let stroke = if (bad) { stroke(paint: black, thickness: 1pt, dash: "dotted") } else {
    black + 0.5pt
  }
  box(if (bold) { acc(syll) } else { syll }, stroke: stroke, outset: (y: 3pt, x: 1pt))
}
// Unused optional position
#let no(x) = math.cancel(x)
#let bad-sm(x) = sm(x, bad: true)
#let bad-acc(x) = underline(stroke: (dash: "dotted"))[#acc(x)]

#align(center)[
  #grid(
    columns: n + 1,
    align: center,
    column-gutter: 0.4em,
    row-gutter: 0.6em,

    [(1.64) #h(1em)], ["#acc[Daugh]-], [ter!"], [the], acc[Cloud], acc[God], [#acc[said],], ["You], sm[must], [be], [#sm[jo]-], [king,], none,

    none, [(W)], [S], [W], [S], [W], [S], [W], [S], [W], [S], [(w)], no[(w)]
  )
]
Even though there are stressed syllables in W positions and unstressed syllables in S positions, all stress maxima, indicated with #sm(bold: false)[boxes], are found only in S positions, and the optional positions at the end are either unused or correspond to unstressed syllables. Therefore, the line is considered metrical.

Another example shows that Wilson occasionally skips the initial weak syllable to form a _headless line_.
#align(center)[
  #grid(
    columns: n + 1,
    align: center,
    column-gutter: 0.4em,
    row-gutter: 0.6em,

    [(12.291) #h(1em)], none, acc[bring], acc[cruel], acc[blasts], [to], sm[break], [the], [#acc[ship],], [des-], acc[pite], none, none,

    none, no[(W)], [S], [W], [S], [W], [S], [W], [S], [W], [S], no[(w)], no[(w)]
  )
]
Alternatively, this could be scanned as having "cruel" take two syllables, so that the head is restored. But I think this sounds worse. In general, there are often multiple ways of assigning stresses to syllables, and it is often a matter of taste which variation sounds best. This is doubly so when we must also consider the elision of syllables to form _sonorant sequences_.

In the theory as presented so far, syllables and positions have been functionally equivalent (even if S and W don't always correspond to "stressed" and "weak"). However, sometimes we would like to combine, or _elide_, two adjacent syllables into one position, as if we are quickly saying them and they blur together. Most obviously, this can happen when two unstressed#footnote[Halle and Keyser don't require that the vowels be unstressed, but I added this requirement] vowels occur consecutively. Consider saying "the Achaean"; when "the" is stressed, the phrase is four syllables, but when "the" is unstressed, as if saying "th'Achaean", it takes only three. This is a useful tool for poets to fit what are technically more syllables into the rhythm of iambic pentameter. Consider the following line with twelve syllables:

#align(center)[
  #grid(
    columns: n + 1,
    align: center,
    column-gutter: 0.4em,
    row-gutter: 0.6em,

    [(1.272) #h(1em)], [To-], [#sm[morr]-], [ow], sm[call], [the], [A-], [#bad-sm[chae]-], [an], bad-sm[chiefs], [to], [#bad-acc[mee]-], [ting],

    none, [(W)], [S], [W], [S], [W], [S], [W], [S], [W], [S], [(w)], [(w)]
  )
]
This line would not be considered to be in the meter if pronounced this way, since there are stress maxima in W-positions and a stressed syllable in a w position.
Since there are at most twelve positions, there is no other possible correspondence to positions, unless we are allowed to merge two syllables. But doing so shows that the line is actually in iambic pentameter:
#let elide(l, r) = math.overshell([#l #r])
#align(center)[
  #grid(
    columns: n,
    align: center,
    column-gutter: 0.4em,
    row-gutter: 0.6em,

    [To-], [#sm[morr]-], [ow], sm[call], elide[the][A-], [#sm[chae]-], [an], sm[chiefs], [to], [#sm[mee]-], [ting], none,

    [(W)], [S], [W], [S], [W], [S], [W], [S], [W], [S], [(w)], no[(w)]
  )
]
This is also much closer to how someone would naturally say the line. Therefore, the Halle-Keyser rules allow two consecutive, weak syllables to correspond to the same position if they are separated by vowels. This is also allowed if the syllables are separated by the _sonorant consonants_: m, n, r, l, w, y as in yacht, and ng as in thing. Thus, a position may correspond to either a single syllable, or a _sonorant sequence_. One more example:
#align(center)[
  #grid(
    columns: n + 1,
    align: center,
    column-gutter: 0.4em,
    row-gutter: 0.6em,

    [(5.126) #h(1em)], [in-], sm[dulged], [her], sm[own], [de-], sm[si-], elide[re,][and], sm[she], [made], acc[love], none, none,

    none, [(W)], [S], [W], [S], [W], [S], [W], [S], [W], [S], no[(w)], no[(w)]
  )
]
Here, the r sound at the end of "desire" and the vowel of "and" form a sonorant sequence.

Having implemented computer procedures to parse a dictionary file of words broken into syllables, enumerate all possible assignments of a set of syllables to positions (including elision to sonorant sequences), and compute whether an assignment satisfies the Halle-Keyser rules, it remained to manually add syllabizations for all the words present in Wilson's translation that are not in the CMUDict file I was using. While "Odysseus" and "Poseidon" are present, "Telemachus," "Polyphemus," "Temese," "Ogygia," and many other Greek names for people, creatures, and places are not. Some regular English words, like "banqueters," "distaff," and "sauntered" are also missing. For the first chapter alone, I needed to enter forty-three lines like the following:
#align(center)[`MENELAUS  M EH2 - N AH0 - L EY1 - AH0 S`]
Thankfully the specific value of of vowels don't matter for the downstream procedure, but I still needed to consult Wilson's pronunciation guide to get the stresses right. I ended up only being able to do the first chapter's worth of transcriptions.

The statistics of the words missing from the general-purpose dictionary are interesting in their own right. Across the entire translation, there are 1,573 missing words, and 669 after removing duplicates. More than 60% of the 669 only show up once, and only 32, fewer than 5%, occur more than ten times. Those words occur in total 945 times in the poem. By far the most frequent is "Telemachus," which occurs 201 times. Twenty-two of the most frequently used words refer to individual people, three ("Ithacans," "Achaeans," and "Phaecians"), refer to peoples, "Phaecia" and "Dulichium" refer to places, and one, "Argos," is either a city, a mythical giant, or the dog of Odysseus. The four remaining words are all regular English words: "libations" is used 16 times, "deathless" 28, "godlike" 37, and "swineherd" 63. Used to refer to Eumaeus, "swineherd" is the second-most common missing word, and the man is referred to more by that noun than his own name! The remaining three English words are used in Homeric epithets and stock phrases of the form "give/make/pour libations for a god/the deathless gods/the dead," the epithet "deathless" almost always coming before "gods," and "godlike" being, in Wilson's words, the "standard approbatory epithet" for "mortal characters, and their accessories." It is also interesting that almost all of the words used most frequently here that are not common in everyday English are either proper nouns or two-syllable compound words. To me, the reason for this and for the mostly simple language used throughout Wilson's translation is the demanding constraints of iambic pentameter as a meter, as well as Wilson's related goal of matching the line count of the ancient Greek source.

The distribution of the words not commonly found in English  already reveals much about Wilson's translation, but it is still a secondary concern compared to the meter she uses. First, under the assumption that most or all lines should be metrical, the Halle-Keyser theory, and scansion in general, can indicate how a line should be pronounced out loud or in one's head. Second, the few lines that are deemed unmetrical illuminate a lot about my program and inspire questions about Wilson's work. There are only four such lines in the first chapter. First, my program thinks that
#align(center)[
  #grid(
    columns: n + 1,
    align: center,
    column-gutter: 0.4em,
    row-gutter: 0.6em,

    [(1.108) #h(1em)], [and], [#sm[play]-], [ing], [#sm[check]-], [ers.], [Quick,], [at-], [#sm[ten]-], [tive], [#acc[house]-], [#bad-acc[slaves]], none,

    none, [(W)], [S], [W], [S], [W], [S], [W], [S], [W], [S], [(w)], no[(w)]
  )
]
is unmetrical because the procedure processes hyphenated compound words as if there were no hyphen at all, and this does not take into account the fact that the second word in a compound word has less stress. The only syllabization of "slaves" in the dictionary file I use has strong stress on the pronounced vowel, so this violates the restriction of (w) positions to unstressed syllables. I can easily fix this by adding another syllabization of the word without stress (although this is inelegant). Second and third are two lines that do not work if the pronunciations of certain place names from Wilson's guide at the end of the book are followed:
#align(center)[
  #grid(
    columns: n + 1,
    align: center,
    column-gutter: 0.4em,
    row-gutter: 0.6em,

    [(1.246) #h(1em)], [of], [#sm[Sa]-], [me,], [Zac-], [#bad-sm[yn]-], [thus,], [Du-], [#sm[li]-], [chi-], [um,], none, none,

    none, [(W)], [S], [W], [S], [W], [S], [W], [S], [W], [S], no[(w)], no[(w)]
  )
]
#align(center)[
  #grid(
    columns: n + 1,
    align: center,
    column-gutter: 0.4em,
    row-gutter: 0.6em,

    [(1.260) #h(1em)], [from], [#sm[sai]-], [ling], [in], sm[swift], sm[ships], [to], [Eph-], [#bad-sm[y]-], [ra], none, none,

    none, [(W)], [S], [W], [S], [W], [S], [W], [S], [W], [S], no[(w)], no[(w)]
  )
]
(In the second line, we can't turn the first two syllables of "Ephyra" into a sonorant sequence because there would be only nine syllables, and a headless line would put a stress maximum right after the first S position.) Both of these lines agree with the metric if we move the primary stress one syllable forward to *Zac*-yn-thus and *Eph*-y-ra, respectively. Lastly,
#align(center)[
  #grid(
    columns: n + 1,
    align: center,
    column-gutter: 0.4em,
    row-gutter: 0.6em,

    [(1.316) #h(1em)], [As], [for], [the], acc[gift], [you], acc[feel], [in-], [#sm[spir]-], [ed], [to], bad-acc[give], [me],

    none, [(W)], [S], [W], [S], [W], [S], [W], [S], [W], [S], [(w)], [(w)]
  )
]
is considered unmetrical because of the stress on a (w) position. No one would say it like this; this is a downside to only allowing sonorant sequences to be formed from unstressed syllables. Otherwise, the line would be scanned as
#align(center)[
  #grid(
    columns: n,
    align: center,
    column-gutter: 0.4em,
    row-gutter: 0.6em,

    [As], [for], [the], acc[gift], [you], acc[feel], [in-], sm(
      elide[spir-][ed],
    ), [to], bad-acc[give], [me],

    [(W)], [S], [W], [S], [W], [S], [W], [S], [W], [S], [(w)], [(w)]
  )
]
It can also be fixed by manually adding a two-syllable variant of "inspired" to the dictionary. Therefore, there are really only two lines in the first chapter of Wilson's translation that could be classified as unmetrical. This raises further questions— did Wilson originally have a different pronunciation in mind, change it in the poem, but forget to update the pronunciation guide? What evidence exists for how these proper nouns were originally pronounced? Have these sounds changed over time, even in English-language classics alone? Did Wilson and other poets and interpreters have any choice in which stress pattern to follow?

Lastly, while I only able to complete the syllabizations for the missing words from the first chapter, there are 1,945 lines that are missing words. There are 2,136 (others) that are considered unmetrical and 8,200 that are recognized as iambic pentameter. This estimate that 20% of the lines are unmetrical is extremely conservative, because when creating a readable text file from the PDF of the translation, some lines in the poem ended up being split into two lines in the file, and others ended up concatenated with adjacent lines.

The _Odyssey_ and its translation by Emily Wilson are fascinating from a linguistic and poetic perspective, and use of blank verse by the latter is just one of many areas to explore. I chose this direction because scansion is well-suited to be a programming project, but also it is easy to explain to people who aren't familiar with the software aspect. This project also made me much more comfortable scanning metric poetry on my own (by hand), and I am much more confident that when I read any poetry, and especially the _Odyssey_, that I will put the stresses in the right place. Finally, through analyzing the few lines that my program flagged, as well as the less-common words that Wilson uses, I gained greater knowledge of her reasons for the translation choices she made.

