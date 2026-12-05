"""The Newton-Raphson iteration of a time step that does not converge.

MXITER bounds both the linear solver's iterations and the Newton-Raphson
iterations of a time step (Package_Model.f90; options/test_solver.py checks a
solver that runs out of them). With STOPC 1e-14 ft, below the round-off of
heads of a few hundred feet (about 6e-14 ft), the Newton-Raphson iteration
cannot meet its criterion while PGMRES, asked for 0.01*STOPC relative to the
residual, still solves each system: after 40 iterations the run must stop with
a message naming the component, node and layer where the change was largest
(Package_Matrix.f90 GetMaxHDeltaNode_CompID).
"""
import re

import pytest


def test_newton_iterations_exhausted(scenarios):
    m = scenarios.model("opt_newton_mxiter")
    m.set_end("10/02/1990_24:00")
    m.set_main("MSOLVE", 2)
    m.set_main("MXITER", 40)
    m.set_main("STOPC", "1e-14")
    with pytest.raises(RuntimeError) as err:
        m.run()
    msg = re.sub(r"\s*\n\s*\*?\s*", " ", str(err.value))
    assert re.search(r"Desired convergence at (GROUNDWATER|STREAM|LAKE) node was not achieved\.", msg), msg[-800:]
    assert re.search(r"node = \d+", msg) and "Difference =" in msg, msg[-800:]
