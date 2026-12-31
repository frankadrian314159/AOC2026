I was initially not using AI for these puzzles. For the Day10 puzzle I got stuck after about 8 days of working on the puzzle.
The initial solution for Part 1 was working, using an A* search to find the shortest path. When i (finally) got to Part 2, I
continuesd with the same approach, only moving the set of robots using the same instruction stream. However, my initial solution
was too slow. I resorted to asking Claude Code for suggestions to speed it up. It suggested two things: My first solution had
used a simple sequence to hold the queue, which I was re-sorting at each step. The LLM suggested switching this to a sorted-set
based priority queue. The second recommendation was to sharpen the heuristic used in the A* search. I let the AI implement both
of these changes. These changes sped up the algorithm enough to finish this day's puzzles.