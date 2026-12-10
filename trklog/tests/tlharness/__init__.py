"""trklog scenario test harness.

One scenario catalogue drives two editions of the same 5250 program: the
RPG original through Genie, and the Node.js edition through its HTTP API.
Every step is captured in the reduced Genie "5250" format, checked against
the scenario's assertions and compared with the golden capture recorded from
the RPG.  See trklog/docs/TEST-PLAN.md.
"""
