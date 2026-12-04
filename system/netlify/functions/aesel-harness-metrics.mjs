import {createHash} from "node:crypto";
import {dashboardReport} from "../../../aesel/src/dashboard-report.mjs";

const headers = {"Content-Type":"application/json","Cache-Control":"private, no-store",
  "Access-Control-Allow-Origin":"https://aesel.app","Access-Control-Allow-Methods":"GET, POST, OPTIONS",
  "Access-Control-Allow-Headers":"Authorization, Content-Type"};
const reply = (statusCode, data) => ({statusCode,headers,body:JSON.stringify(data)});

export function createHandler({authorize, connect}) {
  return async event => {
    const method = event.httpMethod;
    if (method === "OPTIONS") return reply(204,null);
    if (!["GET","POST"].includes(method)) return reply(405,{error:"GET or POST required"});
    if (Object.keys(event.queryStringParameters || {}).length) return reply(400,{error:"Unexpected filter"});
    let database;
    try {
      const user = await authorize({authorization:event.headers?.authorization || event.headers?.Authorization});
      if (!user?.sub) return reply(401,{error:"Sign in to see harness metrics"});
      let report;
      if (method === "POST") {
        if (event.isBase64Encoded || typeof event.body !== "string" || Buffer.byteLength(event.body)>128*1024)
          return reply(413,{error:"Snapshot exceeds limit"});
        try {
          const body = JSON.parse(event.body);
          if (body.destination !== createHash("sha256").update(user.sub).digest("hex"))
            return reply(403,{error:"The collector is linked to another account"});
          report = dashboardReport(body.report);
        } catch { return reply(400,{error:"Invalid metrics snapshot"}); }
      }
      database = await connect();
      const collection = database.db.collection("aesel-harness-metrics-private");
      if (method === "GET") {
        const doc = await collection.findOne({_id:user.sub},{projection:{_id:0, report:1}});
        return reply(200,{report:doc?.report ?? null});
      }
      // The unique owner key and window predicate preserve the newest report
      // when delayed deliveries race. An older upsert hits the existing key.
      try {
        await collection.updateOne({_id:user.sub,"report.window.until":{$lte:report.window.until}},
          {$set:{report}},{upsert:true});
      } catch (error) {
        if (error.code !== 11000) throw error;
        // Another upload can win the first insert with an older snapshot.
        await collection.updateOne({_id:user.sub,"report.window.until":{$lte:report.window.until}},{$set:{report}});
      }
      return reply(200,{received:true});
    } catch { return reply(503,{error:"Harness metrics are unavailable"}); }
    finally { await database?.disconnect?.().catch(()=>{}); }
  };
}

export async function handler(event) {
  const [{authorize},{connect}] = await Promise.all([
    import("../../backend/authorization.mjs"), import("../../backend/database.mjs"),
  ]);
  return createHandler({authorize,connect})(event);
}
