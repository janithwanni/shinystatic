# Sourced from R with source_python(): its functions become R functions.
def summarise(values):
    """Mean and spread of a list of numbers."""
    n = len(values)
    mean = sum(values) / n
    sd = (sum((v - mean) ** 2 for v in values) / (n - 1)) ** 0.5
    return {"n": n, "mean": round(mean, 3), "sd": round(sd, 3)}
