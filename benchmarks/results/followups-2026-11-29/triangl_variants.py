# Makes, from `triangl` built ahead of time by the tree after task 163
# (timed-B.mjs), the two builds edited by hand that `time_triangl.sh` times:
#
#   timed-Bx.mjs  `attempt` as the tree before 163 built it: its global
#                 assignment `E.set`, and no assigner declared;
#   timed-Ba.mjs  the assigner made by a function of the unit's, `A5`, as a
#                 global's cell is made by its resolver, rather than written
#                 by `attempt` itself.
#
#   python3 triangl_variants.py <directory holding timed-B.mjs>
import re
import sys

d = sys.argv[1].rstrip('/') + '/'
built = open(d + 'timed-B.mjs').read()
start = built.index('{procedure: "attempt",')
# `attempt`'s descriptor runs to the next procedure's or definition's.
end = start + 10 + re.search(r'\{(procedure|define): ', built[start + 10:]).start()
attempt = built[start:end]
assignment = r'\(S5 \?\? \(S5 = R\.globalAssigner\(E, "\*answer\*"\)\)\)\(\$t6\);'
# The fast form and the resumable form each assign once.
assert len(re.findall(assignment, attempt)) == 2 and attempt.count(' let S5 = null;') == 1

reverted = re.sub(assignment, 'E.set("*answer*", $t6);', attempt.replace(' let S5 = null;', ''))
open(d + 'timed-Bx.mjs', 'w').write(built[:start] + reverted + built[end:])

made = re.sub(assignment, '(S5 ?? A5())($t6);',
              attempt.replace(' let S5 = null;',
                              ' let S5 = null; const A5 = () => (S5 = R.globalAssigner(E, "*answer*"));'))
open(d + 'timed-Ba.mjs', 'w').write(built[:start] + made + built[end:])
