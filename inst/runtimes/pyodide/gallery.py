# The Python half of the reticulate shim (shims/reticulate), run inside Pyodide.
#
# R talks to it through one function, _gallery_dispatch(op, json) -> json, which
# runtime.js calls synchronously (Pyodide runs in the webR worker, so a call is a
# plain function call; only booting Pyodide is asynchronous).
#
# Values cross as tagged JSON, and both directions follow reticulate's
# conversion table (https://rstudio.github.io/reticulate/#type-conversions):
#   R -> Python: length-1 vector -> scalar, longer vector -> list, named list ->
#   dict, unnamed list -> list, matrix/array -> numpy.ndarray, data.frame ->
#   pandas.DataFrame, NULL -> None, factor -> list of str.
#   Python -> R: the reverse; a list of one scalar type becomes an atomic vector,
#   a tuple stays a list, a dict becomes a named list, an ndarray an R array,
#   a DataFrame a data.frame. Anything else stays in Python and R gets a handle.
# Each answer is {"ok": <value>} or {"error": "<Type>: <message>"}, plus "out",
# anything printed to stdout/stderr during the call (reticulate shows it in R).
#
# Numbers: NaN / Inf are not JSON, so they travel as the strings "NaN", "Inf",
# "-Inf"; a missing value (R's NA) is null.

import builtins as _builtins
import contextlib as _contextlib
import datetime as _dt
import importlib as _importlib
import io as _io
import json as _json
import math as _math
import sys as _sys
import traceback as _traceback

_handles = {0: _sys.modules["__main__"], 1: _builtins}
_next = [2]
_INT32 = 2**31 - 1


def _np():
    return _sys.modules.get("numpy")


def _pd():
    return _sys.modules.get("pandas")


def _keep(obj):
    if obj is _handles[0] or obj is _handles[1]:   # __main__ and builtins keep their ids
        return 0 if obj is _handles[0] else 1
    i = _next[0]
    _next[0] += 1
    _handles[i] = obj
    return i


def _handle(obj):
    kind = type(obj).__name__
    mod = type(obj).__module__
    return {
        "t": "obj",
        "id": _keep(obj),
        "callable": callable(obj),
        "class": [f"{mod}.{kind}" if mod != "builtins" else f"python.builtin.{kind}"],
    }


# ---- Python -> R ----------------------------------------------------------

def _num(x):
    if x is None:
        return None
    if isinstance(x, float):
        if _math.isnan(x):
            return "NaN"
        if _math.isinf(x):
            return "Inf" if x > 0 else "-Inf"
    return x


def _scalar_kind(x):
    if isinstance(x, bool):
        return "lgl"
    if isinstance(x, int):
        return "int" if -_INT32 <= x <= _INT32 else "dbl"
    if isinstance(x, float):
        return "dbl"
    if isinstance(x, str):
        return "chr"
    return None


def _vector(kind, values):
    if kind == "dbl":
        values = [_num(None if v is None else float(v)) for v in values]
    return {"t": kind, "v": values}


def _from_numpy(arr):
    np = _np()
    k = arr.dtype.kind
    if k == "b":
        kind, vals = "lgl", arr.flatten(order="F").tolist()
    elif k in "iu":
        big = arr.size and (int(arr.max()) > _INT32 or int(arr.min()) < -_INT32)
        kind = "dbl" if big else "int"
        vals = arr.flatten(order="F").tolist()
    elif k == "f":
        kind, vals = "dbl", arr.flatten(order="F").tolist()
    elif k in "US":
        kind, vals = "chr", [str(v) for v in arr.flatten(order="F").tolist()]
    elif k == "M":
        kind = "posixct"
        vals = [None if np.isnat(v) else v.astype("datetime64[us]").astype("int64") / 1e6
                for v in arr.flatten(order="F")]
        return {"t": kind, "v": [_num(v) for v in vals], "dim": list(arr.shape)}
    else:
        return None
    out = _vector(kind, vals)
    out["dim"] = list(arr.shape)
    return out


def _from_series(s):
    pd = _pd()
    if isinstance(s.dtype, pd.CategoricalDtype):
        return {"t": "factor", "levels": [str(c) for c in s.cat.categories],
                "v": [None if c < 0 else int(c) + 1 for c in s.cat.codes.tolist()]}
    k = s.dtype.kind
    if k in "biufM":
        if s.isna().any() and k in "biu":
            out = _vector("dbl", [None if v != v else float(v) for v in s.astype("float64").tolist()])
            return out
        conv = _from_numpy(s.to_numpy())
        if conv is not None:
            conv.pop("dim", None)
            if k == "f":   # pandas NaN in a float column is a missing value
                conv["v"] = [None if v == "NaN" else v for v in conv["v"]]
            return conv
    vals = s.tolist()
    kinds = {_scalar_kind(v) for v in vals if v is not None and not (isinstance(v, float) and _math.isnan(v))}
    if len(kinds) == 1:
        kind = kinds.pop()
        return _vector(kind, [None if v is None or (isinstance(v, float) and _math.isnan(v)) else v for v in vals])
    return {"t": "list", "v": [_to_r(v) for v in vals]}


def _to_r(obj):
    np, pd = _np(), _pd()
    if obj is None:
        return {"t": "null"}
    # datetime before date: a datetime is a date too. Naive times are taken as UTC.
    if isinstance(obj, _dt.datetime):
        t = obj if obj.tzinfo else obj.replace(tzinfo=_dt.timezone.utc)
        return {"t": "posixct", "v": [t.timestamp()]}
    if isinstance(obj, _dt.date):
        return {"t": "date", "v": [(obj - _dt.date(1970, 1, 1)).days]}
    k = _scalar_kind(obj)
    if k:
        return _vector(k, [obj])
    if np is not None:
        if isinstance(obj, np.ndarray):
            if obj.ndim == 0:
                return _to_r(obj.item())
            conv = _from_numpy(obj)
            if conv is not None:
                return conv
            return {"t": "list", "v": [_to_r(v) for v in obj.tolist()]}
        if isinstance(obj, np.generic):
            return _to_r(obj.item())
    if pd is not None:
        if isinstance(obj, pd.DataFrame):
            cols = [_from_series(obj[c]) for c in obj.columns]
            rn = None
            if not isinstance(obj.index, pd.RangeIndex):
                rn = [str(i) for i in obj.index.tolist()]
            return {"t": "df", "names": [str(c) for c in obj.columns], "cols": cols, "rownames": rn}
        if isinstance(obj, (pd.Series, pd.Index)):
            return _from_series(pd.Series(obj))
    if isinstance(obj, list):
        kinds = {_scalar_kind(v) for v in obj}
        if obj and len(kinds) == 1 and None not in kinds:
            return _vector(kinds.pop(), obj)
        if obj and kinds <= {"int", "dbl"} and None not in kinds:
            return _vector("dbl", obj)
        return {"t": "list", "v": [_to_r(v) for v in obj]}
    if isinstance(obj, tuple):
        return {"t": "list", "v": [_to_r(v) for v in obj]}
    if isinstance(obj, dict):
        return {"t": "list", "names": [str(k) for k in obj.keys()], "v": [_to_r(v) for v in obj.values()]}
    return _handle(obj)


def _out(obj, convert):
    return _to_r(obj) if convert else _handle(obj)


# ---- R -> Python ----------------------------------------------------------

def _val(kind, v):
    if v is None:
        return float("nan") if kind == "dbl" else None
    if kind == "dbl":
        if isinstance(v, str):
            return {"NA": float("nan"), "NaN": float("nan"), "Inf": float("inf"), "-Inf": float("-inf")}[v]
        return float(v)
    if kind == "int":
        return int(v)
    if kind == "lgl":
        return bool(v)
    return v


def _from_r(x):
    t = x["t"]
    if t == "null":
        return None
    if t == "obj":
        return _handles[x["id"]]
    if t in ("dbl", "int", "lgl", "chr"):
        vals = [_val(t, v) for v in x["v"]]
        if x.get("names"):
            return dict(zip(x["names"], vals))
        if x.get("scalar"):
            return vals[0]
        return vals
    if t == "list":
        vals = [_from_r(v) for v in x["v"]]
        if x.get("names"):
            return dict(zip(x["names"], vals))
        return vals
    if t == "array":
        np = _np() or _import_or_explain("numpy", "an R matrix or array")
        dtype = {"dbl": "float64", "int": "int32", "lgl": "bool", "chr": "str"}[x["type"]]
        vals = [_val(x["type"], v) for v in x["v"]]
        if x["type"] == "chr":
            vals = ["" if v is None else v for v in vals]
        return np.array(vals, dtype=dtype).reshape(x["dim"], order="F")
    if t == "df":
        pd = _pd() or _import_or_explain("pandas", "an R data.frame")
        cols = {}
        for name, col in zip(x["names"], x["cols"]):
            if col["t"] == "factor":
                codes = [None if c is None else col["levels"][c - 1] for c in col["v"]]
                cols[name] = pd.Categorical(codes, categories=col["levels"])
            else:
                cols[name] = [_val(col["t"], v) for v in col["v"]]
        df = pd.DataFrame(cols)
        if x.get("rownames"):
            df.index = x["rownames"]
        return df
    if t == "factor":
        return [None if c is None else x["levels"][c - 1] for c in x["v"]]
    raise TypeError(f"cannot convert an R value of kind {t!r} to Python")


def _import_or_explain(name, what):
    try:
        return _importlib.import_module(name)
    except ImportError:
        raise ImportError(
            f"converting {what} needs {name}, which is not loaded; add it to "
            f"`runtimes: reticulate: options: packages:` in _shinystatic.yml") from None


# ---- operations -----------------------------------------------------------

def _op_run(a):
    exec(compile(a["code"], a.get("file", "<string>"), "exec"), _handles[0].__dict__)
    return {"t": "null"}


def _op_eval(a):
    return _out(eval(a["code"], _handles[0].__dict__), a.get("convert", True))


def _op_import(a):
    try:
        mod = _importlib.import_module(a["module"])
    except ModuleNotFoundError as e:
        top = a["module"].split(".")[0]
        raise ModuleNotFoundError(
            f"No module named {top!r} in the browser's Python (Pyodide). A package that "
            f"is not in the standard library must be listed under `runtimes: reticulate: "
            f"options: packages:` in _shinystatic.yml, and must exist as a Pyodide package.") from e
    return _handle(mod)


def _op_getattr(a):
    return _out(getattr(_handles[a["id"]], a["name"]), a.get("convert", True))


def _op_hasattr(a):
    return _to_r(hasattr(_handles[a["id"]], a["name"]))


def _op_setattr(a):
    setattr(_handles[a["id"]], a["name"], _from_r(a["value"]))
    return {"t": "null"}


def _op_getitem(a):
    return _out(_handles[a["id"]][_from_r(a["key"])], a.get("convert", True))


def _op_setitem(a):
    _handles[a["id"]][_from_r(a["key"])] = _from_r(a["value"])
    return {"t": "null"}


def _op_call(a):
    f = _handles[a["id"]]
    args = [_from_r(v) for v in a.get("args", [])]
    kwargs = {k: _from_r(v) for k, v in zip(a.get("names", []), a.get("kwargs", []))}
    return _out(f(*args, **kwargs), a.get("convert", True))


def _op_to_r(a):
    return _to_r(_handles[a["id"]])


def _op_from_r(a):
    return _handle(_from_r(a["value"]))


def _op_str(a):
    obj = _handles[a["id"]]
    return _to_r(str(obj) if a.get("str") else repr(obj))


def _op_dir(a):
    return _to_r(dir(_handles[a["id"]]))


def _op_len(a):
    return _to_r(len(_handles[a["id"]]))


def _op_main_names(a):
    return _to_r([k for k in _handles[0].__dict__ if not k.startswith("_")])


def _op_release(a):
    if a["id"] > 1:
        _handles.pop(a["id"], None)
    return {"t": "null"}


def _op_version(a):
    return _to_r({"python": _sys.version.split()[0], "platform": _sys.platform,
                  "modules": sorted(m for m in _sys.modules if "." not in m and not m.startswith("_"))})


_OPS = {k[4:]: v for k, v in dict(globals()).items() if k.startswith("_op_")}


def _gallery_dispatch(op, payload):
    buf = _io.StringIO()
    try:
        with _contextlib.redirect_stdout(buf), _contextlib.redirect_stderr(buf):
            res = {"ok": _OPS[op](_json.loads(payload) if payload else {})}
    except BaseException as e:  # SystemExit too: it must not take the worker down
        tb = _traceback.extract_tb(e.__traceback__)
        res = {"error": f"{type(e).__name__}: {e}", "where": tb[-1].name if tb else None}
    out = buf.getvalue()
    if out:
        res["out"] = out
    return _json.dumps(res)
