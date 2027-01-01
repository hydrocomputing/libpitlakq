# libpitlakq

The compiled Fortran part of PITLAKQ. It is a separate package because the
Fortran code rarely changes, while the Python code of PITLAKQ changes often.

## Language

**PITLAKQ**:
The pit lake model that users install and run. It is the only intended user of
libpitlakq.
_Avoid_: The application, the parent project

**Release**:
One version of libpitlakq, made of one **Build** for each supported combination
of platform and Python version. A missing Build for a **Best-effort platform**
does not make it incomplete.
_Avoid_: Upload, publish (for the whole release)

**Build**:
The compiled Fortran code for one platform and one Python version.
_Avoid_: Binary, artifact

**conda-forge build**:
The Fortran code of a **Release**, compiled by conda-forge instead of by this project. It
appears after the **Release**, which is complete without it.
_Avoid_: Build (without conda-forge)

**Best-effort platform**:
A platform whose missing **Build** never blocks a **Release**. Intel Mac is the
only one.
_Avoid_: Optional platform, unsupported platform

**Reference model**:
A PITLAKQ model with fixed input that is run to check a **Build**.
_Avoid_: Test model, example, tutorial

**Reference results**:
The trusted output of a **Reference model**, which the output of every checked
**Build** has to match within a tolerance.
_Avoid_: Expected output, baseline
