import { sfuScenario } from "../helpers/sfu/harness.js";
import { w1mMeshMultiMachine, w3MeshRtt } from "../helpers/sfu/scenarios/index.js";

describe("SFU: WebRTC network baselines", function () {
  this.timeout(600_000);

  sfuScenario(w1mMeshMultiMachine, 120_000);
  sfuScenario(w3MeshRtt, 120_000);
});
