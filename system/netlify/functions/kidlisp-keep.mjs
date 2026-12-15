// kidlisp-keep.mjs - KidLisp Keeps NFT Status & Analysis API
// 
// GET  /api/kidlisp-keep?piece=cow          - Check piece status and traits
// GET  /api/kidlisp-keep?piece=cow&analyze  - Full static analysis
//
// Minting is handled separately via the oven server or CLI

import { authorize, handleFor, hasAdmin } from "../../backend/authorization.mjs";
import { loadKidlispPiece } from "../../backend/kidlisp-read.mjs";
import { connect } from "../../backend/database.mjs";
import { respond } from "../../backend/http.mjs";
import { analyzeKidLisp, ANALYZER_VERSION } from "../../backend/kidlisp-analyzer.mjs";
import { defaultKeepsContract, getKeepsContractAddress } from "../../backend/tezos-keeps-contract.mjs";

const NETWORK = process.env.TEZOS_NETWORK || "mainnet";

async function lookupPiece(pieceName) {
  const database = await connect();
  try {
    const contract = await getKeepsContractAddress({
      db: database.db,
      network: NETWORK,
      fallback: defaultKeepsContract(NETWORK),
    });
    return { contract, piece: await loadKidlispPiece(database, pieceName) };
  } finally {
    await database.disconnect();
  }
}

async function checkMintStatus(pieceName, contract) {
  const key = Buffer.from(pieceName, "utf8").toString("hex");
  const api = NETWORK === "mainnet" ? "api.tzkt.io" : `api.${NETWORK}.tzkt.io`;
  const url = `https://${api}/v1/contracts/${contract}/bigmaps/content_hashes/keys/${key}`;
  try {
    const response = await fetch(url, { signal: AbortSignal.timeout(10000) });
    // TzKT returns No Content for a key never written. An HTTP error or an
    // unexpected response must not be interpreted as an available name.
    if (response.status === 204) return { minted: false };
    if (response.status !== 200) throw Error("TzKT unavailable");
    const data = await response.json();
    if (data.key !== key || typeof data.active !== "boolean") throw Error("Unexpected key");
    if (!data.active) return { minted: false };
    if (typeof data.value !== "string" || !/^\d+$/.test(data.value)) throw Error("Invalid token ID");
    return {
      minted: true,
      tokenId: data.value,
      objktUrl: `https://${NETWORK === "mainnet" ? "" : "ghostnet."}objkt.com/tokens/${contract}/${data.value}`,
    };
  } catch (error) {
    console.error("Error checking mint status:", error);
    return { error: true };
  }
}

// GET: Check piece status and optionally analyze
async function handleGet(event) {
  const pieceName = event.queryStringParameters?.piece?.replace(/^\$/, "");
  const doAnalyze = "analyze" in (event.queryStringParameters || {});
  
  if (!pieceName) {
    return respond(400, { 
      error: "Missing 'piece' parameter",
      usage: {
        status: "GET /api/kidlisp-keep?piece=cow",
        analyze: "GET /api/kidlisp-keep?piece=cow&analyze",
      }
    });
  }
  
  try {
    const { contract, piece } = await lookupPiece(pieceName);
    
    if (!piece) {
      return respond(404, { 
        error: "Piece not found",
        piece: pieceName,
        canMint: false,
      });
    }
    
    // Check if already minted
    const mintStatus = await checkMintStatus(pieceName, contract);
    
    if (mintStatus.error) return respond(503, { error: "Keep status unavailable", canMint: false });
    // Get owner handle
    let ownerHandle = null;
    if (piece.user) {
      ownerHandle = await handleFor(piece.user);
      if (ownerHandle) ownerHandle = `@${ownerHandle}`;
    }
    
    // Build basic response
    const result = {
      piece: pieceName,
      exists: true,
      owner: ownerHandle || "@anon",
      minted: mintStatus.minted,
      canMint: !mintStatus.minted && !!piece.user,
      contract,
      network: NETWORK,
    };
    
    // Add mint details if minted
    if (mintStatus.minted) {
      result.tokenId = mintStatus.tokenId;
      result.objktUrl = mintStatus.objktUrl;
    }
    
    // Analyze source code if requested
    if (doAnalyze && piece.source) {
      const analysis = analyzeKidLisp(piece.source);
      result.analysis = {
        version: ANALYZER_VERSION,
        ...analysis,
      };
    } else if (piece.source) {
      // Always include basic metrics
      const lines = piece.source.split("\n");
      result.lineCount = lines.length;
      result.charCount = piece.source.length;
    }
    
    // Add timestamps
    if (piece.timestamp) {
      result.created = new Date(piece.timestamp).toISOString();
    }
    if (piece.updated) {
      result.updated = new Date(piece.updated).toISOString();
    }
    
    return respond(200, result);
    
  } catch (error) {
    console.error("Error checking piece:", error);
    return respond(500, { error: "Failed to check piece status" });
  }
}

// POST: Request minting (authenticated)
// This endpoint validates and queues the mint request
// Actual minting happens via separate service
async function handlePost(event) {
  // Parse body
  let body;
  try {
    body = JSON.parse(event.body || "{}");
  } catch {
    return respond(400, { error: "Invalid JSON body" });
  }
  
  const pieceName = body.piece?.replace(/^\$/, "");
  
  if (!pieceName) {
    return respond(400, { error: "Missing 'piece' in request body" });
  }
  
  // Authenticate user
  const user = await authorize(event.headers);
  if (!user) {
    return respond(401, { error: "Authentication required" });
  }
  
  // Check if user has a handle
  const userHandle = await handleFor(user.sub);
  if (!userHandle) {
    return respond(403, { 
      error: "You need an @handle to mint keeps",
      help: "Visit aesthetic.computer/handle to claim your handle",
    });
  }
  
  // Check admin status for bypass
  const isAdmin = await hasAdmin(user);
  
  try {
    const { contract, piece } = await lookupPiece(pieceName);
    
    if (!piece) {
      return respond(404, { error: `Piece '$${pieceName}' not found` });
    }
    
    // Check ownership (unless admin)
    if (!isAdmin && piece.user !== user.sub) {
      const ownerHandle = piece.user ? await handleFor(piece.user) : null;
      return respond(403, { 
        error: "You don't own this piece",
        owner: ownerHandle ? `@${ownerHandle}` : "another user",
      });
    }
    
    // Check if already minted
    const mintStatus = await checkMintStatus(pieceName, contract);
    if (mintStatus.error) {
      return respond(503, { error: "Keep status unavailable" });
    }
    if (mintStatus.minted) {
      return respond(409, {
        error: "This piece has already been minted",
        tokenId: mintStatus.tokenId,
        objktUrl: mintStatus.objktUrl,
      });
    }
    
    // Analyze the piece for traits
    const analysis = analyzeKidLisp(piece.source);

    // Return mint request details
    // The actual minting will be done by the oven server or CLI
    return respond(200, {
      approved: true,
      piece: pieceName,
      owner: `@${userHandle}`,
      ownerSub: user.sub,
      analysis: {
        version: ANALYZER_VERSION,
        traits: analysis.traits,
        lineCount: analysis.lineCount,
        complexity: analysis.complexity,
        categories: analysis.categoryNames,
      },
      mintEndpoint: `${process.env.OVEN_URL || "https://oven.aesthetic.computer"}/mint-keep`,
      message: "Mint request validated. Use the mintEndpoint to complete minting.",
    });
    
  } catch (error) {
    console.error("Mint validation error:", error);
    return respond(500, { 
      error: "Mint validation failed",
      details: error.message,
    });
  }
}

export async function handler(event, context) {
  console.log(`📥 kidlisp-keep: ${event.httpMethod}`);
  
  if (event.httpMethod === "GET") {
    return handleGet(event);
  } else if (event.httpMethod === "POST") {
    return handlePost(event);
  } else {
    return respond(405, { error: "Method not allowed" });
  }
}
