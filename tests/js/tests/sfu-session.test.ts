import { sfuScenario } from "../helpers/sfu/harness.js";
import { t20MeshManagerLossy, t21ColocatedCall, t22SharedService, t23CrossExecutorRoom, t24PolicyService } from "../helpers/sfu/scenarios/index.js";

describe("SFU: Session surface", function () {
  this.timeout(600_000);

  sfuScenario(t20MeshManagerLossy);
  // Starts two executors with Holochain and the prepared test languages.
  sfuScenario(t21ColocatedCall, 900_000);
  // Starts two executors: one runs the SFU service for both.
  sfuScenario(t22SharedService, 300_000);
  // Starts three executors: SDK sessions on each join one room on executor 1's service.
  sfuScenario(t23CrossExecutorRoom, 300_000);
  // Starts four executors: the call policy names the service the rooms live on.
  sfuScenario(t24PolicyService, 900_000);
});
