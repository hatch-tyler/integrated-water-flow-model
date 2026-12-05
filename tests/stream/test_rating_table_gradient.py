"""A stream rating table whose slope (flow per depth) does not keep growing or
shrinking (Class_PairedData.f90 CheckGradientMonotonicity, checked for every
stream node of versions 4.0 to 4.21): the model warns that the iterative
solution may have problems, and runs.

Stream.dat gives each node the depths 0, 2, 5, 15, 25 ft with flows whose slope
grows (367, 855, 1573, 2253 cfs/ft at node 1); node 1's last flow lowered to
30000 cfs makes the last slope (1097) smaller than the one before.
"""
import iwfm_harness as h


def test_non_monotonic_rating_table_gradient_warns(scenarios):
    m = scenarios.model("rating_gradient")
    m.set_end("10/03/1990_24:00")
    path = m.pp / "Stream.dat"
    lines = h._read(path)
    i = next(k for k, ln in enumerate(lines)
             if not h._is_comment(ln) and ln.split()[:4] == ["1", "300.0", "0.0", "0.00"])
    assert lines[i + 4].split() == ["25.0", "41568.45"]
    lines[i + 4] = "                         25.0      30000.00\n"
    h._write(path, lines)
    run = m.run()
    assert run.n_steps == 3
    text = " ".join(run.log.split())
    assert "The gradient of the rating table at stream node 1 is not monotonicaly increasing or decreasing!" in text
    assert "stream node 2 is not" not in text
