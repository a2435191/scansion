#align(center)[
  #title("A computer program to recognize poetic meter")
  CLASS 2627 | Will Bradley | 18 December, 2026
]

Our class used the 2017 translation of the _Odyssey_ by Emily Wilson. Like most other English poetry, it is in iambic pentameter. While reading the Wikipedia article about the topic, I found a section on "Theories of iambic pentameter." This took me to the page on _generative metrics_, which are attempts to make rigorous the difference between poetry in iambic pentameter and poetry in a different meter, or free verse, or prose. I implemented the earliest such theory, that of Morris Halle and Samuel Keyser, as a computer program. I experimented with running it on samples from Shakespeare, the Halle and Keyser paper, and Wilson's translation. It classifies all but two lines of Wilson's first chapter as iambic pentameter.
