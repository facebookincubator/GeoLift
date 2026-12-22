# GeoLift

> **Looking for the GeoLift R package?** It now lives at [facebookincubator/GeoLift-Legacy](https://github.com/facebookincubator/GeoLift-Legacy). This repository is the Python package.

GeoLift is Meta's open-source Python library for geo lift tests. Declare a geographic holdout on Meta ads (GeoLift can design one for you), then measure incrementality with your own data and synthetic-control estimators.

Documentation: https://facebookincubator.github.io/GeoLift/

## Install

```sh
pip install geolift            # design, study submission, analysis and plots
pip install "geolift[plots]"   # also save plots as image files
```

GeoLift is tested on Python 3.11 to 3.14. On Python 3.15, installing builds osqp and qdldl from source until they publish Python 3.15 wheels. Submitting a study needs no other package: GeoLift calls the Study Declaration API over HTTPS with the Python standard library. On macOS with Python from python.org, first run `Install Certificates.command` once, from your version's folder in `/Applications` (for example `/Applications/Python 3.14/`); otherwise submitting fails with `CERTIFICATE_VERIFY_FAILED`.

## Quickstart

Declare a two-geo holdout, then analyze it. Every argument is set once: the token in `CONNECTION`, which every call reuses, and the submission arguments in `SUBMIT`. Declaring needs your own IDs and token, so `ready_to_submit` stays `False` and the example prints the planned settings; the analysis runs as it is. With your values in place and `ready_to_submit = True`, `validate=True` has Meta check the study without creating it; remove it to create the study.

```python
from datetime import datetime
from zoneinfo import ZoneInfo
from geolift import (
    ALL_OTHER_GEOS, analyze_geo_study, Columns, Connection, Intervention,
    SavedSettings, submit_geo_study, SubmitArgs,
)
from geolift.datasets import simulate_lift, simulated_example_panel

access_token = "<ACCESS_TOKEN>"  # never save a real token in code
CONNECTION = Connection(access_token=access_token)  # api_version="v26.0", timeout=30.0
SUBMIT = SubmitArgs(
    **CONNECTION,
    business_id="1234567890123456",  # placeholder: your business ID
    name="GeoLift walkthrough",
    cell_name="Geo holdout",
    adaccounts=["1234567890"],  # placeholder: your ad account IDs
    validate=True,  # Meta checks the study and saves nothing; remove to create it
)
PACIFIC = ZoneInfo("America/Los_Angeles")
COLUMNS = Columns(outcome_var="conversions", geo_var="geo", date_var="date")

planned = SavedSettings.from_holdout(
    # Comscore markets here; US states (r-) and ZIP codes (z-1_) work too. Mixing
    # levels works, but we advise against it: analysis then needs allow_mixed_levels.
    holdout_geos=["com-2001", "com-2002"],
    start_time=datetime(2030, 12, 16, tzinfo=PACIFIC),  # midnight Pacific
    end_time=datetime(2030, 12, 30, tzinfo=PACIFIC),  # exclusive
    intervention=Intervention.GO_DARK,
)
# With your own IDs and token in SUBMIT, set ready_to_submit = True to declare the
# study; once created, save the returned settings before the study starts.
ready_to_submit = False
if ready_to_submit:
    settings = submit_geo_study(planned, **SUBMIT)
else:
    settings = planned
print(settings)

panel = simulated_example_panel()  # 25 simulated geos, daily
outcomes = simulate_lift(panel, settings.holdout_geos, "2030-12-16", lift=-0.10)
analysis = analyze_geo_study(
    outcomes, settings, exposed=ALL_OTHER_GEOS, **COLUMNS, connection=CONNECTION
)
print(analysis)
```

In a script, keep this code under `if __name__ == "__main__":`, since GeoLift's worker processes re-import the script. `geolift/examples/geolift_walkthrough.ipynb` runs one study end to end: design, submission, reading back and updating, analysis and plots.

## License

GeoLift is MIT licensed, as found in the LICENSE file.
