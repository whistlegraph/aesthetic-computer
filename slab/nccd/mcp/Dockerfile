# nccd-mcp, hosted (hosted.mjs). No dependencies: Node's own http, crypto and fetch.
FROM node:22-alpine
WORKDIR /app
COPY tools.mjs hosted.mjs ./
RUN mkdir -p /app/data && chown node:node /app/data
USER node
ENV PORT=3000 NCCD_MCP_DATA=/app/data
EXPOSE 3000
CMD ["node", "hosted.mjs"]
