# coding: utf-8
"""
Functions for detecting a wet threshols indication in settings or
observation pkl object var names
"""
def detect_threshold(wt):
    """
    Detect if a linear unit is present in a string. If it is, return a boolean,
    the position of the substring and the conversion factor to meters
    """
    wt = wt.lower()
    has = False
    pos = 1
    coeff = -9999.0
    if 'cm' in wt:
        has = True
        pos = wt.index('cm')
        coeff = 0.01
    elif 'mm' in wt:
        has = True
        pos = wt.index('mm')
        coeff = 0.001
    elif 'mt' in wt:
        has = True
        pos = wt.index('mt')
        coeff = 1.0
    elif 'm' in wt:
        has = True
        pos = wt.index('m')
        coeff = 1.0
    return has, pos, coeff

def parse_threshold(wt):
    """
    Parse a wet threshold argument and convert it to meters.
    Different sanity checks are applied
    """
    if isinstance(wt,(int, float)):
        wet_threshold = wt
    elif isinstance(wt,str):
        has, pos, coeff = detect_threshold(wt)
        if not has:
            raise ValueError("wet threshold unit can only be cm, mm, mt, m")
        try:
            wet_threshold = float(wt[:pos].strip()) * coeff
        except ValueError:
            raise ValueError("Missing wet threshold numeric value in string")
    else:
        raise ValueError("wet threshold can only be a number or a string")
    if wet_threshold < 0:
        raise ValueError("wet threshold cannot be negative")
    if wet_threshold > 220:
        raise ValueError("wet threshold of "+ str(wet_threshold) +
                         " mt is too high to be true (even for the Congo River)")
    return wet_threshold
