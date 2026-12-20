- workflows: 13 registry workflows with a pass or fail result (DNV-OS-F201 riser, F105 free span,
  jacket checks, riser fatigue, VIV screening, manoeuvring envelope, propeller-rudder, lateral and
  upheaval buckling, elastic buckling, von Mises, FFS campaign, artificial-lift field health) refuse
  a misspelled key in their block, naming it, and list in `inputs_not_used` the supplied inputs
  their method does not read, for example the rudder area and aspect ratio under Söding/Brix. The
  check is `digitalmodel.common.workflow_inputs.refuse_unknown_keys`. The unused-input sweep now
  removes a block echoed at the top of a summary file, and the list is regenerated (#5415).
