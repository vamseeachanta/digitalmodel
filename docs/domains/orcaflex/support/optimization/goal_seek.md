**RE: OrcaFlex | Goal Seek Analysis**

Dear Vamsee

Yes we have some examples that use the fsolve module from the scipy optimize toolbox to iterate through some design variables until a certain target has been reached.
<https://docs.scipy.org/doc/scipy/reference/generated/scipy.optimize.fsolve.html>

For the 0.2 m roller clearance example, extract [Orcina's 2018 Python automation package](https://www.orcina.com/wp-content/uploads/ugm/Python-Automation-2018.zip). Set the working directory to `4. Stinger tip clearance`, which contains `E01 Explicit Geometry Stinger.dat`, and run `FinalRollerClearance.py` from there.

For the towed fish depth example, extract [Orcina's 2013 Python automation package](https://www.orcina.com/wp-content/uploads/ugm/Python-automation-2013.zip). Set the working directory to `3. Optimisation`, which contains `Towed Fish.dat`, and run `TowedFish.py` from there. This script was written for Python 2 and needs adjustment to run under Python 3.

The example packages are hosted by the vendor and their download locations may change. If a link is unavailable, request the corresponding package from vendor support.

To use the [repository scripts](../../../../../scripts/python/digitalmodel/analysis/), invoke the script by its full path after changing into the model directory.

Both of these examples work by running through iterative static solves. For your first case that you mention below you would need to run dynamics and check for a threshold etc being exceeded before resetting the wave height and increasing it. This is more of an iterative approach (so simply changing wave height and rerunning) so could be done without fsolve say.

There are many Python optimisation tools available, fsolve was one we happened to use for our examples, but you may want to consider others.

Best Regards

<vendor support engineer>

====================

From: <name> <email>
Sent: [date removed]
To: Orcina <email>
Subject: OrcaFlex | Goal Seek Analysis

Dear Support,

Do you have a good example of goal seek analysis using python. Some examples, I want to achieve are below

a/ Get a parameter value (MBR) by varying wave height (WaveHeight)

b/ achieve top angle (declination) by varying catenary length (Line, Length[3])

Thank you,
Vamsee
