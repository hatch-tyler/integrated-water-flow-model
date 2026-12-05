"""Water supply adjustment (WSA) input errors (WSA_ANN.f90 New, CompileVarAggregation,
CheckVariableLocationAggregationConsistency and ANNModel_New).

Each case writes a valid WSA input set for the SampleModel with a v4.2 stream
(iwfm_harness/wsa.py, format in its docstring), breaks one entry and loads the
model with it through IW_Model_WSA_New: loading must stop with a fatal message
naming the problem, never crash or go on. One case is also run through the
Simulation program, which takes the WSA file as its second argument.
"""
import re
import subprocess

import pytest

import iwfm_harness as h
from iwfm_harness import stream
from iwfm_harness import wsa as W


def flat(text):
    """As conftest.flat: line breaks, the logger's '*' margins and repeated blanks collapsed."""
    text = re.sub(r"\s*\n\s*\*?\s*", " ", text)
    return re.sub(r"[ \t]+", " ", text)

# The valid input set: WSA 1 at stream node 17 (season and a generic variable, one
# hidden layer of two neurons), WSA 2 at node 5 (runoff of reach 1, no hidden layer)
VARS = [W.Var(1, "season"), W.Var(2, "generic", 1.0, "TAF", column=1), W.Var(3, "runoff", 1e-6, "MCF")]
AGG = [(1, 1, None, []), (1, 2, None, []), (2, 3, W.LOC_STRM_REACH, [1])]
ANNS = [W.ANN(1, hidden=[W.Layer([2, 1], [0.1, 0.2], [[0.01, 0.02], [0.03, 0.04]])],
              output=W.Layer([0], [1.0], [[0.5, 0.5]]), conv=86400.0, out_min=0.0, out_max=10.0,
              scaling={1: (400.0, 500.0), 2: (0.0, 50.0)}),
        W.ANN(2, hidden=[], output=W.Layer([0], [2.0], [[0.001]]), conv=86400.0)]


def _order(i):
    return [1, 2] if i == 1 else [3]


def _write(m, hist=False, ann=True, wsas=None, hist_cols=None):
    W.write_main(m.sim / W.WSA_MAIN, wsas or [(1, 17, "WSA_A"), (2, 5, "WSA_B")], VARS, AGG,
                 ann_file=W.ANN_FILE if ann else "", hist_file=W.HIST_FILE if hist else "",
                 generic_file=W.GEN_FILE, var_out=W.VAR_OUT, wsa_out=W.WSA_OUT, hist_cols=hist_cols)
    W.write_ann(m.sim / W.ANN_FILE, ANNS, _order)
    stamps = W.daily_stamps(10, 1, 1990, 5)
    W.write_time_series(m.sim / W.GEN_FILE, [(t, [1.0, 2.0]) for t in stamps])
    W.write_time_series(m.sim / W.HIST_FILE, [(t, [500.0]) for t in stamps], factor=86400.0)


def _replace(path, old, new):
    text = path.read_text(encoding="latin-1")
    assert text.count(old) == 1, f"{path.name}: {old!r} found {text.count(old)} times"
    path.write_text(text.replace(old, new), encoding="latin-1", newline="")


def _load(model):
    """Load the model through IW_Model_WSA_New (the run fails at start-up)."""
    def nothing(model):
        return {}
    model.run_api(nothing, wsa_file=W.WSA_MAIN, timeout=300)


# file, old text, new text, phrase of the fatal message
MAIN, ANN = W.WSA_MAIN, W.ANN_FILE
CASES = {
    # WSA locations
    "strm_node_not_in_model": (MAIN, "1   17   1   WSA_A", "1   99   1   WSA_A",
                               "Stream node 99 listed for WSA application is not in the model!"),
    "wsa_id_repeated": (MAIN, "2   5   2   WSA_B", "1   5   2   WSA_B", "WSA ID 1 is used more than once!"),
    "strm_node_repeated": (MAIN, "2   5   2   WSA_B", "2   17   2   WSA_B",
                           "Stream node 17 is listed for more than one WSA!"),
    "wsa_line_malformed": (MAIN, "2   5   2   WSA_B", "2   x   2   WSA_B",
                           "An error occurred reading WSA application location and WSA name!"),
    # variables
    "var_type_unknown": (MAIN, "3  4  1e-06  MCF", "3  15  1e-06  MCF",
                         "Variable type 15 listed for the calculation of WSA is not recognized!"),
    "var_id_repeated": (MAIN, "3  4  1e-06  MCF", "2  4  1e-06  MCF",
                        "Variable ID number 2 for WSA calculations is defined more than once!"),
    "var_line_malformed": (MAIN, "3  4  1e-06  MCF", "3  x  1e-06  MCF",
                           "Error in reading variable ID and variable type for WSA calculations!"),
    "var_factor_malformed": (MAIN, "3  4  1e-06  MCF", "3  4  abc  MCF",
                             "Error in reading the conversion factor for variable ID 3"),
    "generic_column_missing": (MAIN, "2  1  1  1.0  TAF", "2  1",
                               "A column number from the generic timeseries variable file must be specified"),
    "generic_column_too_large": (MAIN, "2  1  1  1.0  TAF", "2  1  3  1.0  TAF",
                                 "Column number 3 listed for variable ID 2 for WSA calculations must be between 1 and "
                                 "the number of columns (2) in the generic timeseries input file!"),
    "generic_file_missing": (MAIN, f"    {W.GEN_FILE:<24} / GENFL", f"    {'':<24} / GENFL",
                             "Generic timeseries input file must be specified when variable type 1 is used!"),
    # aggregation
    "agg_line_malformed": (MAIN, "    2  3  11  1\n", "    2  x\n",
                           "Error in reading WSA ID and variable ID for variable aggregation"),
    "agg_wsa_unknown": (MAIN, "    2  3  11  1\n", "    7  3  11  1\n",
                        "WSA ID 7 listed in variable aggregation methods is not recognized!"),
    "agg_var_unknown": (MAIN, "    2  3  11  1\n", "    2  9  11  1\n",
                        "Variable ID 9 listed for variable aggregation for WSA 2 is not recognized!"),
    "agg_loc_type_unknown": (MAIN, "    2  3  11  1\n", "    2  3  3  1\n",
                             "Location type 3 listed for variable aggregation for WSA 2 is not recognized!"),
    "agg_loc_type_malformed": (MAIN, "    2  3  11  1\n", "    2  3  x  1\n",
                               "Error in reading location type for variable aggregation for WSA 2"),
    "agg_location_not_in_model": (MAIN, "    2  3  11  1\n", "    2  3  11  9\n",
                                  "Stream reach 9 listed for WSA 2 variable aggregation locations is not in the IWFM model!"),
    "agg_location_ids_missing": (MAIN, "    2  3  11  1\n", "    2  3  11\n",
                                 "Error in reading location IDs (Stream reach) for variable aggregation for WSA 2"),
    "agg_locations_missing": (MAIN, "    2  3  11  1\n", "    2  3\n",
                              "Location type and locations must be listed for the aggregation of variable ID 3 for WSA 2!"),
    "agg_stream_var_at_elements": (MAIN, "    2  3  11  1\n", "    2  3  2  1  2\n",
                                   "For WSA variable aggregation, location type must be either 1 or 11 when variable type is 4!"),
    "agg_element_var_at_stream_nodes": (MAIN, "3  4  1e-06  MCF", "3  11  1e-06  MCF",
                                        "location type must be either 2 or 4 when variable type is 11!"),
    "agg_pumping_at_stream_nodes": (MAIN, "3  4  1e-06  MCF", "3  10  1e-06  MCF",
                                    "location type must be either 2 or 4 when variable type is 10!"),
    # ANN parameter file: layers
    "ann_wsa_unknown": (ANN, "   1   1   2\n", "   9   1   2\n",
                        "WSA ID 9 listed for ANN model parameters is not valid!"),
    "ann_wsa_repeated": (ANN, "   2   0   \n", "   1   0   \n",
                         "WSA ID 1 is listed more than once for ANN model parameters!"),
    "ann_layers_malformed": (ANN, "   1   1   2\n", "   1   x   2\n",
                             "Error in reading the WSA ID and the number of hidden layers"),
    "ann_neurons_missing": (ANN, "   1   1   2\n", "   1   1\n",
                            "Error in reading the number of neurons in each hidden layer of the ANN model for WSA ID 1!"),
    "ann_layers_negative": (ANN, "   1   1   2\n", "   1   -1   2\n",
                            "Number of hidden layers for the ANN model of WSA ID 1 cannot be negative!"),
    "ann_neurons_zero": (ANN, "   1   1   2\n", "   1   1   0\n",
                         "Each hidden layer of the ANN model for WSA ID 1 must have at least one neuron!"),
    # ANN parameter file: scaling
    "scaling_wsa_unknown": (ANN, "   2  86400.0  -999.0", "   8  86400.0  -999.0",
                            "WSA ID 8 listed for ANN model scaling parameters is not valid!"),
    "scaling_wsa_repeated": (ANN, "   2  86400.0  -999.0", "   1  86400.0  -999.0",
                             "WSA ID 1 is listed more than once for ANN model scaling parameters!"),
    "scaling_malformed": (ANN, "   2  86400.0  -999.0  -999.0  3", "   2  86400.0  -999.0  -999.0  x",
                          "Error in reading WSA ID, conversion factor, minimum and maximum output values"),
    "scaling_var_unknown": (ANN, "   2  86400.0  -999.0  -999.0  3", "   2  86400.0  -999.0  -999.0  8",
                            "Input variable ID 8 listed for ANN model scaling parameters is not valid!"),
    "scaling_var_not_used": (ANN, "   2  86400.0  -999.0  -999.0  3", "   2  86400.0  -999.0  -999.0  1",
                             "Input variable ID 1 listed for scaling parameters is not used as a variable for WSA ID 2!"),
    "scaling_second_var_unknown": (ANN, "            2  0.0  50.0", "            8  0.0  50.0",
                                   "Input variable ID 8 listed for ANN model scaling parameters is not valid!"),
    "scaling_second_var_not_used": (ANN, "            2  0.0  50.0", "            3  0.0  50.0",
                                    "Input variable ID 3 listed for scaling parameters is not used as a variable for WSA ID 1!"),
    # ANN parameter file: weights and biases
    "weights_wsa_unknown": (ANN, "   2  1  1  0", "   6  1  1  0",
                            "WSA ID 6 listed for ANN weights and biases is not valid!"),
    "weights_line_malformed": (ANN, "   2  1  1  0", "   2  x  1  0",
                               "Error in reading WSA ID, layer and neuron numbers for ANN weights and biases!"),
    "weights_layer_out_of_range": (ANN, "   2  1  1  0", "   2  2  1  0",
                                   "Layer 2 listed for ANN weights and biases of WSA ID 2 is not valid; it must be between 1 and 1"),
    "weights_layer_repeated": (ANN, "   1  2  1  0", "   1  1  1  0",
                               "ANN weights and biases for layer 1 of WSA ID 1 are listed more than once!"),
    "weights_layer_missing": (ANN, "   2  1  1  0  2.0  0.001\n", "",
                              "ANN weights and biases for layer 1 of WSA ID 2 are not defined!"),
    "weights_too_few": (ANN, "   2  1  1  0  2.0  0.001", "   2  1  1  0  2.0",
                        "Error in reading activation code, bias and weights for WSA ID 2, layer 1!"),
    "weights_neuron_out_of_range": (ANN, "   2  1  1  0", "   2  1  2  0",
                                    "Neuron 2 listed for ANN weights and biases of WSA ID 2, layer 1 is not valid; "
                                    "it must be between 1 and 1!"),
    "weights_second_neuron_out_of_range": (ANN, "          2  1  0.2", "          3  1  0.2",
                                           "Neuron 3 listed for ANN weights and biases of WSA ID 1, layer 1 is not valid"),
    "weights_second_neuron_malformed": (ANN, "          2  1  0.2", "          x  1  0.2",
                                        "Error in reading activation code, bias and weights for WSA ID 1, layer 1!"),
    "weights_second_neuron_too_few": (ANN, "          2  1  0.2  0.03  0.04", "          2  1  0.2  0.03",
                                      "Error in reading activation code, bias and weights for WSA ID 1, layer 1!"),
    "activation_unknown": (ANN, "   1  1  1  2", "   1  1  1  5",
                           "Activation code 5 listed for WSA ID 1, layer 1 and neuron 1 is not recognized!"),
    "activation_unknown_second_neuron": (ANN, "          2  1  0.2", "          2  7  0.2",
                                         "Activation code 7 listed for WSA ID 1, layer 1 and neuron 2 is not recognized!"),
}


@pytest.fixture(scope="module")
def check_base(inputs):
    """The valid input set loads (so each case fails for its own error)."""
    m = inputs.model("wsa_base")
    stream.convert_to_v42(m)
    _write(m)
    _load(m)
    return True


def _fatal(model, phrase):
    try:
        _load(model)
    except RuntimeError as e:
        text = flat(str(e))
    else:
        pytest.fail(f"loading did not stop (expected a fatal message with {phrase!r})")
    assert "FATAL" in text, f"failed without a fatal message (crash?):\n{text}"
    assert flat(phrase) in text, f"message does not contain {phrase!r}:\n{text}"


@pytest.mark.parametrize("case", sorted(CASES))
def test_wsa_input_error(inputs, check_base, case):
    """Each broken entry of the WSA main file or the ANN parameter file stops
    loading the model with a message naming it."""
    name, old, new, phrase = CASES[case]
    m = inputs.model(f"wsa_{case}")
    stream.convert_to_v42(m)
    _write(m)
    _replace(m.sim / name, old, new)
    _fatal(m, phrase)


def test_historical_flows_and_ann_both_given(inputs):
    """A historical stream flow file (historical run) and an ANN parameter file
    (ANN run) exclude each other."""
    m = inputs.model("wsa_hist_and_ann")
    stream.convert_to_v42(m)
    _write(m, hist=True, ann=True, hist_cols=[1, 1])
    _fatal(m, "Either historical stream flows file or ANN parameter file must be specified!")


@pytest.mark.parametrize("col,phrase", [
    (0, "Historical stream flow column numbers (IFWCOL) must be greater than zero"),
    (2, "Historical stream flow column number (IFWCOL) 2 for WSA ID 2 is greater than the number of "
        "columns (1) in the historical stream flow file!")])
def test_historical_flow_column(inputs, col, phrase):
    """In a historical run each WSA's column of the historical flow file must be
    in the file."""
    m = inputs.model(f"wsa_hist_col_{col}")
    stream.convert_to_v42(m)
    _write(m, hist=True, ann=False, hist_cols=[1, col])
    _fatal(m, phrase)


def test_wsa_file_not_found(inputs):
    """A WSA file name that does not exist stops loading with the name."""
    m = inputs.model("wsa_no_file")
    stream.convert_to_v42(m)
    _fatal(m, W.WSA_MAIN)


def test_simulation_program_wsa_error(inputs):
    """The Simulation program reads the WSA file named by its second argument
    (from the PreProcessor binary file) and stops with exit status 1 and the
    message when it is wrong."""
    for prog in ("PreProcessor", "Simulation"):
        if h.executable(prog) is None:
            pytest.skip(f"no {prog} executable next to the library")
    m = inputs.model("wsa_exe_error")
    stream.convert_to_v42(m)
    _write(m)
    _replace(m.sim / MAIN, "1   17   1   WSA_A", "1   99   1   WSA_A")
    p = m.run_program("PreProcessor", "Preprocessor", m.PP_FILE)
    assert p.returncode == 0
    proc = subprocess.run([str(h.executable("Simulation")), m.SIM_FILE, W.WSA_MAIN], cwd=m.sim,
                          capture_output=True, text=True, encoding="latin-1", timeout=300,
                          stdin=subprocess.DEVNULL)
    text = flat((m.sim / "SimulationMessages.out").read_text(encoding="latin-1"))
    assert proc.returncode == 1, text[-2000:]
    assert "FATAL" in text and "Stream node 99 listed for WSA application is not in the model!" in text
