"""Water supply adjustment (WSA) inputs for the SampleModel, and the ANN they describe.

A simulation with WSA is given a second file name after the simulation main
file: the Simulation program as its second command-line argument, the library
through IW_Model_WSA_New (``SampleModel.run_api(..., wsa_file=...)``). With a
v4.2 stream component the model then uses the v4.2 WSA stream
(Class_AppStream_v42_WSA.f90), which adds a "water supply adjustment" to the
net inflow of the stream nodes listed in the WSA file. WSA_ANN.f90 computes the
adjustment either

- with an artificial neural network (ANN parameter file; "ANN run"): its inputs
  are model variables aggregated over model features (stream nodes and
  reaches, elements, subregions) or read from a generic time series file, and
  its output is the adjustment, or
- as historical stream flow minus simulated flow ("historical run", to train an
  ANN): the flow out of each WSA node is set to the historical flow and the
  difference is reported as the adjustment.

There is no DWR template for these files; their format, as WSA_ANN.f90 New,
CompileVarAggregation and ANNModel_New read it, is:

WSA main file (``write_main``)::

    NWSA                                    number of WSAs
    HISTFL                                  historical stream flow file (blank: none)
    ID  STRMNODE  IFWCOL  NAME              one line per WSA (IFWCOL: column of HISTFL)
    ANNFL                                   ANN parameter file (blank: none; not with HISTFL)
    GENFL                                   generic variable time series file (blank: none)
    VAROUTFL                                output of the aggregated variables (blank: none)
    WSAOUTFL                                output of the WSAs (blank: none)
    FACTWSAOUT                              factor from model units to output units
    UNITWSAOUT
    NVARS                                   number of ANN input variables
    ID TYPE ...                             one line per variable:
                                              type 1 (generic): ICOL [FACT] [UNIT]
                                              type 2 (season):  nothing
                                              others:           FACT UNIT
    WSAID VARID [LOCTYPE LOCID LOCID ...]   aggregation lines, to the end of the file

Variable types (``VAR_TYPES``) and location types (``LOC_*``) are those of
WSA_ANN.f90 and Package_Misc.f90. A variable's value for a WSA is the sum over
all its aggregation lines for that WSA, times its factor; the ANN inputs of a
WSA are the variables it lists, in the order of the variable list.

ANN parameter file (``write_ann``), three sections::

    WSAID NHIDDEN N1 N2 ...                 per WSA: hidden layers and their neurons
    WSAID CONV OUTMIN OUTMAX VARID VMIN VMAX  per WSA: output conversion, output range,
    VARID VMIN VMAX                           and the range of each input variable
    WSAID LAYER NEURON ACT BIAS W1 W2 ...   per layer (output layer = NHIDDEN+1, one
    NEURON ACT BIAS W1 W2 ...                 neuron): one line per neuron, weights
                                              from each neuron of the layer before

With every range given (none -999) the inputs are scaled to (x-VMIN)/(VMAX-VMIN)
and the output y to y*(OUTMAX-OUTMIN)+OUTMIN, limited to [OUTMIN, OUTMAX];
the result times CONV is the WSA (model units, volume per time step).
Activations: 0 none, 1 ReLU, 2 sigmoid (hidden layers only).
"""
from dataclasses import dataclass, field

import numpy as np

from . import _read

WSA_MAIN = "WSA_MAIN.dat"
ANN_FILE = "WSA_ANN.dat"
GEN_FILE = "WSA_Generic.dat"
HIST_FILE = "WSA_HistFlow.dat"
VAR_OUT = "WSA_Vars.out"
WSA_OUT = "WSA_Out.out"

VAR_TYPES = dict(generic=1, season=2, surface_inflow=3, runoff=4, return_flow=5, pond_drain=6,
                 gain_from_gw=7, diversion_net_bypass=8, deep_perc_recharge=9, pumping=10,
                 precip=11, eta=12, ag_urb_area=13, nvrv_area=14)
LOC_STRM_NODE, LOC_ELEMENT, LOC_SUBREGION, LOC_NODE, LOC_STRM_REACH = 1, 2, 4, 8, 11
NO_SCALING = -999.0
SEASON = {1: 485.0, 2: 485.0, 3: 485.0, 4: 491.0, 5: 491.0, 6: 491.0,
          7: 496.0, 8: 496.0, 9: 496.0, 10: 416.0, 11: 416.0, 12: 416.0}


@dataclass
class Var:
    id: int
    type: str
    factor: float = 1.0      # generic variables: None leaves it out of the line (IWFM uses 1.0)
    unit: str = ""
    column: int = 0          # generic variables: column of the generic file

    def line(self):
        t = VAR_TYPES[self.type]
        if self.type == "generic":
            if self.factor is None:          # factor left out: 1.0 (and the rest of the line is the unit)
                return f"{self.id}  {t}  {self.column}  {self.unit}".rstrip()
            return f"{self.id}  {t}  {self.column}  {self.factor!r}  {self.unit}".rstrip()
        if self.type == "season":
            return f"{self.id}  {t}"
        return f"{self.id}  {t}  {self.factor!r}  {self.unit}".rstrip()


@dataclass
class Layer:
    activation: list        # per neuron
    bias: list              # per neuron
    weights: list           # [neuron][input]


@dataclass
class ANN:
    """The network of one WSA; ``scaling`` maps each input variable ID to (min, max)."""
    wsa_id: int
    hidden: list             # Layer per hidden layer
    output: Layer            # one neuron
    conv: float = 1.0
    out_min: float = NO_SCALING
    out_max: float = NO_SCALING
    scaling: dict = field(default_factory=dict)

    @property
    def scaling_on(self):
        values = [self.out_min, self.out_max] + [v for mm in self.scaling.values() for v in mm]
        return all(v != NO_SCALING for v in values)

    def evaluate(self, x, var_ids):
        """The WSA for inputs x (one per variable in var_ids, list order)."""
        x = np.asarray(x, dtype=float)
        if self.scaling_on:
            lo = np.array([self.scaling[v][0] for v in var_ids])
            hi = np.array([self.scaling[v][1] for v in var_ids])
            x = (x - lo) / (hi - lo)
        for layer in self.hidden:
            z = np.array(layer.weights, dtype=float) @ x + np.array(layer.bias, dtype=float)
            act = np.array(layer.activation)
            x = np.where(act == 2, 1.0 / (1.0 + np.exp(-z)), np.where(act == 1, np.maximum(z, 0.0), z))
        y = float(np.dot(self.output.weights[0], x) + self.output.bias[0])
        if self.scaling_on:
            y = y * (self.out_max - self.out_min) + self.out_min
            y = min(max(y, self.out_min), self.out_max)
        return self.conv * y


def _f(v):
    return repr(float(v))


def write_ann(path, anns, var_order):
    """ANN parameter file for ``anns``; var_order(wsa_id) lists the input variable IDs."""
    lines = ["C  WSA ANN parameters (tests/iwfm_harness/wsa.py)\n",
             "C  WSAID  NHIDDEN  NEURONS...\n"]
    for a in anns:
        lines.append(f"   {a.wsa_id}   {len(a.hidden)}   " + "   ".join(str(len(l.bias)) for l in a.hidden) + "\n")
    lines.append("C  WSAID  CONV  OUTMIN  OUTMAX  VARID  VMIN  VMAX / VARID VMIN VMAX\n")
    for a in anns:
        ids = var_order(a.wsa_id)
        mm = [a.scaling.get(v, (NO_SCALING, NO_SCALING)) for v in ids]
        lines.append(f"   {a.wsa_id}  {_f(a.conv)}  {_f(a.out_min)}  {_f(a.out_max)}  {ids[0]}  {_f(mm[0][0])}  {_f(mm[0][1])}\n")
        for v, (lo, hi) in zip(ids[1:], mm[1:]):
            lines.append(f"            {v}  {_f(lo)}  {_f(hi)}\n")
    lines.append("C  WSAID LAYER NEURON ACT BIAS WEIGHTS / NEURON ACT BIAS WEIGHTS\n")
    for a in anns:
        for k, layer in enumerate(a.hidden + [a.output], start=1):
            for n, (act, b, w) in enumerate(zip(layer.activation, layer.bias, layer.weights), start=1):
                head = f"   {a.wsa_id}  {k}  {n}" if n == 1 else f"          {n}"
                lines.append(head + f"  {act}  {_f(b)}  " + "  ".join(_f(x) for x in w) + "\n")
    with open(path, "w", encoding="latin-1", newline="") as f:
        f.writelines(lines)


def write_main(path, wsas, variables, aggregation, ann_file="", hist_file="", generic_file="",
               var_out="", wsa_out="", factor_out=1.0, unit_out="", hist_cols=None):
    """WSA main file. wsas: [(id, stream node id, name)]; aggregation: [(wsa id, var id,
    loc type or None, [loc ids])]; hist_cols: IFWCOL per WSA (default 1, 2, ...)."""
    hist_cols = hist_cols or list(range(1, len(wsas) + 1))
    L = ["C  WSA main input file (tests/iwfm_harness/wsa.py)\n",
         f"    {len(wsas)}                        / NWSA\n",
         f"    {hist_file:<24} / HISTFL\n"]
    L += [f"    {i}   {node}   {col}   {name}         / WSA {i}\n"
          for (i, node, name), col in zip(wsas, hist_cols)]
    L += [f"    {ann_file:<24} / ANNFL\n",
          f"    {generic_file:<24} / GENFL\n",
          f"    {var_out:<24} / VAROUTFL\n",
          f"    {wsa_out:<24} / WSAOUTFL\n",
          f"    {_f(factor_out):<24} / FACTWSAOUT\n",
          f"    {unit_out:<24} / UNITWSAOUT\n",
          f"    {len(variables)}                        / NVARS\n"]
    L += [f"    {v.line()}\n" for v in variables]
    L.append("C  WSAID  VARID  [LOCTYPE  LOCIDS...]\n")
    for wsa_id, var_id, loc_type, locs in aggregation:
        rest = "" if loc_type is None else f"  {loc_type}  " + "  ".join(str(x) for x in locs)
        L.append(f"    {wsa_id}  {var_id}{rest}\n")
    with open(path, "w", encoding="latin-1", newline="") as f:
        f.writelines(L)


def write_time_series(path, rows, factor=None):
    """ASCII time series file: rows = [(time stamp, [values])], one record per time step.
    With ``factor`` (historical flows) a conversion factor line follows NCOL."""
    ncol = len(rows[0][1])
    L = ["C  WSA time series (tests/iwfm_harness/wsa.py)\n", f"    {ncol}      / NCOL\n"]
    if factor is not None:
        L.append(f"    {_f(factor)}      / FACT\n")
    L += ["    1      / NSP\n", "    0      / NFQ\n", "           / DSSFL\n"]
    L += [f"  {t}  " + "  ".join(_f(v) for v in vals) + "\n" for t, vals in rows]
    with open(path, "w", encoding="latin-1", newline="") as f:
        f.writelines(L)


def daily_stamps(start_month, start_day, year, n):
    """n daily IWFM time stamps (MM/DD/YYYY_24:00) from the given day."""
    import datetime
    d = datetime.date(year, start_month, start_day)
    return [(d + datetime.timedelta(days=k)).strftime("%m/%d/%Y_24:00") for k in range(n)]


def read_ts_output(path):
    """A text time series output (WSA_Vars.out, WSA_Out.out): (time stamps, values array)."""
    times, values = [], []
    for line in _read(path):
        if line.startswith("*") or not line.strip():
            continue
        toks = line.split()
        times.append(toks[0])
        values.append([float(x) for x in toks[1:]])
    return times, np.array(values)
