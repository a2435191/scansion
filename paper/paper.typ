#align(center)[
  #title("A computer program to recognize poetic meter")
  CLASS 2627 | Will Bradley | 18 December, 2026
]

Our class used the 2017 translation of the _Odyssey_ by Emily Wilson. Like most other English poetry, it is in iambic pentameter. While reading the Wikipedia article about the topic, I found a section on "Theories of iambic pentameter." This took me to the page on _generative metrics_, which are attempts to make rigorous the difference between poetry in iambic pentameter and poetry in a different meter, or free verse, or prose. I implemented the earliest such theory as a computer program. I experimented with running it on samples from Shakespeare, the Halle and Keyser paper, and Wilson's translation. It classifies almost all of Wilson's first chapter as iambic pentameter.

When reading Wilson's book or listening to it being read aloud in class, I would often notice that not every line could be expressed as exactly five _iambs_, in which an unstressed syllable is followed by a stressed one. For example, in Wilson's first chapter (line 11),
#align(center)[Find the beginning. All the other Greeks]
does not conform to this metrical pattern unless extra stress is put on the second word, "the," compared to "find." This is rather awkward, and when reading it one is likely to instead invert the iambic pattern in first foot and have a heavy emphasis on "find" and no emphasis on "the." (This is called a _trochee_.) It is helpful to denote with boldface font the syllables on which greater stress should occur:
#let acc(text) = strong(text)
#align(center)[#acc[Find] the be#acc[ginn]ing. #acc[All] the #acc[oth]er #acc[Greeks]]
// Some lines have one or two additional, unstressed syllables at the end:
// #align(center)[(1.26) #math.thick #acc[There] sat the #acc[god], de#acc[light]ing #acc[in] his #acc[ban]quet.]
Some lines have one or two additional, unstressed syllables at the end, or have only nine syllables.
Of course, there are also many lines like the following (21.378) that fit exactly in five iambs:
#align(center)[At #acc[that], the #acc[suit]ors #acc[all] be#acc[gan] to #acc[laugh]\;]
When and to what degree does Wilson stray from the verse? Are there simple rules that match our intuitive understanding of what counts as iambic pentameter?

To (partially) answer these questions, I have written a computer program that implements the earliest theory of generative metrics, by Halle and Keyser (1972). In its simplest form, the theory classifies lines by the positions of their _stress maxima_, each of which is a stressed syllable that has an unstressed syllable on either side. It expects any line in iambic pentameter to have stress maxima only where we would naturally expect stressed syllables. Any lines that violate this condition are ruled out and classified as _unmetrical_. This allows all lines that fit exactly into five iambs, while also allowing some variation in the rhythm (e.g. the aforementioned trochaic substitution) that is common in poetry, and that any good theory should not filter out. Halle and Keyser's theory also makes accomodations for lines that omit the initial unstressed syllable or add one or two unstressed syllables at the end.

Specifically, the stresses in a line of verse are compared to the sequence of abstract symbols below. While in the simplest case S exactly corresponds to stressed syllables and W and w to weak (unstressed) syllables, they should not be viewed as anything other than abstract _positions_ that are meaningless by themselves (and may not even correspond to individual syllables, as we shall soon see).
#align(center)[(W) S W S W S W S W S (w) (w)]
The Halle-Keyser theory says that a line is metrical if and only if there exists an assignment of its syllables, after some optional elision of consecutive vowels and sonorant consonants (next page), to the abstract positions so that the stress maxima of the line occur only in S positions; i.e., there are no stress maxima in W or w positions. The three symbols in parentheses are each optional, and this encodes our understanding that some metrical lines may have $9$, $11$, or $12$ syllables. The lowercase w positions at the end, if present, must correspond exactly to single, unstressed syllables. That is the extent of the theory for answering the question, "is this line metrical?"

#align(center)[
  (1.64) "#acc[Daugh]ter!" the #acc[Cloud] #acc[God] #acc[said], "You #acc[must] be #acc[jo]king,\
  (W) S W S W S W S W S (w) #math.cancel[(w)]
]

$
  &&#["]#acc[Daugh]&"ter"#[!"] &"the" &#acc[Cloud] &&#acc[God] &&#acc[said], &&#["You] &&#acc[must] &&"be" &&#acc[jo]&&"king",\
  &&"(W)" &"S" &"W" &"S" &&"W" &&"S" &&"W" &&"S" &&"W" &&"S" &&"(w)" &cancel("(w)")
$
