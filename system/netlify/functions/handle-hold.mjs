import { connect } from "../../backend/database.mjs";
import { handleQuarantined } from "../../backend/account-deletion.mjs";
import { createHandleHoldHandler } from "../../backend/handle-hold.mjs";
export const handler = createHandleHoldHandler({ connect, handleQuarantined });
