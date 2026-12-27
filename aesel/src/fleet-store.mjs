// Keep SQLite and its fsyncs off the 60 Hz game thread.
import {parentPort,workerData} from "node:worker_threads";
import {fleetQueue} from "./fleet-queue.mjs";

const queue = fleetQueue(workerData);
parentPort.on("message",({id,op,args}) => {
  try {
    const result = queue[op](args);
    if (result?.changed) {
      const boards = result.changed.map(owner=>[owner,queue.board(owner)]);
      if (boards.length || result.wake) parentPort.postMessage({boards,wake:result.wake});
      delete result.changed;
      delete result.wake;
    }
    parentPort.postMessage({id,result});
    if (op === "close") parentPort.close();
  } catch {
    parentPort.postMessage({id,failed:true});
  }
});
