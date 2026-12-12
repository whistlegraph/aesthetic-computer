import { authorize } from '../../backend/authorization.mjs';
import { connect } from '../../backend/database.mjs';
import { createTranscriptHandler } from '../../backend/aesel-transcripts.mjs';
export const handler=createTranscriptHandler({authorize,connect});
