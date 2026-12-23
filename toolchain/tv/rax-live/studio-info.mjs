import { readFile } from "node:fs/promises";
import defaults from "./studio-info.json" with {type:"json"};

export const validTitle=title=>typeof title==="string" &&
  /^[a-zA-Z0-9][a-zA-Z0-9 .!?_-]{1,30}$/.test(title) && title===title.trim();

export function parseBrand(source) {
  const {title,description,tags,hashtags}=source;
  if (!validTitle(title) || typeof description!=="string" || !description.trim() ||
      description.length>3500 || /[<>\u0000-\u0008\u000B-\u001F]/.test(description))
    throw Error("Check the title and description");
  for (const list of [tags,hashtags]) {
    if(!Array.isArray(list) || !list.length || list.length>8 ||
       list.some(s=>typeof s!=="string" || !/^[A-Za-z][A-Za-z0-9]{1,23}$/.test(s)) ||
       new Set(list.map(s=>s.toLowerCase())).size!==list.length)
      throw Error("Use unique words for tags and hashtags");
  }
  return {title,description:description.trim()+"\n\n"+hashtags.map(s=>"#"+s).join(" "),tags};
}

export const streamInfo=parseBrand(defaults);
export async function loadBrand(path=process.env.RAX_TV_INFO,title) {
  const source=path ? JSON.parse(await readFile(path,"utf8")) : defaults;
  return parseBrand(title===undefined ? source : {...source,title});
}

if (import.meta.main) {
  try {
    const {title,description,tags}=await loadBrand();
    console.log(JSON.stringify({youtube:{title,description},twitch:{title,category:"Art",tags},
      tiktok:{title,topic:"Gaming | Others"},instagram:{title}},null,2));
  } catch {console.error("Check studio-info.json or RAX_TV_INFO.");process.exitCode=1;}
}
