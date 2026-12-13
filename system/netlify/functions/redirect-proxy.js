// Redirect Proxy, 24.01.28.00.16
// For authorizing clients via the VSCode Extension both on desktop and on the web.
// Transcribed from: https://github.com/estruyf/vscode-redirect/blob/main/pages/index.tsx

import { defaultTemplateStringProcessor as html } from "../../public/aesthetic.computer/lib/helpers.mjs";

async function fun(event, context) {
  const { queryStringParameters } = event;
  const state = queryStringParameters.state;
  const tenant = event.path.indexOf("sotce") > -1 ? "sotce" : "aesthetic";

  let url = "";

  if (state) {
    const decodedUrl = new URL(decodeURIComponent(state));
    Object.keys(queryStringParameters).forEach((key) => {
      if (key !== "state") {
        decodedUrl.searchParams.set(key, queryStringParameters[key]);
      }
    });

    if (
      decodedUrl.href &&
      (decodedUrl.href.startsWith("vscode://") ||
        decodedUrl.href.startsWith("vscode-insiders://") ||
        decodedUrl.href.includes(".github.dev") ||
        decodedUrl.href.includes(".gitpod.io") ||
        decodedUrl.href.startsWith("https://vscode.dev"))
    ) {
      url = decodedUrl.href;
    }
  }

  // AC wears the shared sign-in card (public/auth0/page.css). Sotce Net keeps
  // its own plain page: it is another tenant with another look.
  const ac = tenant === "aesthetic";
  const style = ac
    ? `<link rel="stylesheet" href="/auth0/page.css" />
        <style>
          mark { background: none; color: #b3261e; font-weight: 600; }
          h1 code { background: none; padding: 0; font: inherit; }
        </style>`
    : `<style>
          body {
            background: white;
            color: black;
            font-family: arial;
            display: flex;
            width: 100vw;
            height: 100vh;
            margin: 0;
          }
          h1 {
            font-family: sans-serif;
            font-weight: normal;
          }
          code {
            font-size: 120%;
            color: pink;
            opacity: 0.75;
          }
          a {
            color: black;
          }
          #wrapper {
            margin: auto;
          }
          mark {
            background-color: maroon;
            color: pink;
          }
        </style>`;

  const body = html`
    <!doctype html>
    <html lang="en">
      <head>
        <meta charset="UTF-8" />
        <meta name="viewport" content="width=device-width, initial-scale=1.0" />
        <title>
          Logging in... ·
          ${tenant === "aesthetic" ? "Aesthetic Computer" : "Sotce"}
        </title>
        ${style}
      </head>
      <body class="${ac ? "ac-page" : ""}">
        <div id="wrapper" class="${ac ? "ac-card" : ""}">
          <h1>Redirecting to <code>Visual Studio Code!</code></h1>
          <p>
            ${url
              ? `In case you are not redirected, <a href="${url}" title="Open Visual Studio Code">click here</a>.`
              : "<mark>No redirect URL provided</mark>"}
          </p>
        </div>
        <script>
          // Redirection logic here if needed
          if ("${url}") {
            window.location.href = "${url}";
          }
        </script>
      </body>
    </html>
  `;

  return { statusCode: 200, headers: { "Content-Type": "text/html" }, body };

  // return url
  //   ? { statusCode: 302, headers: { Location: url } }
  //   : { statusCode: 200, body: "No redirect URL provided" };
}

export const handler = fun;
