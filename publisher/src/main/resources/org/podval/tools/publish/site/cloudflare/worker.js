import { redirectTarget } from "./rewrite.js";
import aliases from "./collection-aliases.json";

function decodedPathname(pathname) {
  try { return decodeURIComponent(pathname); }
  catch (e) { return null; }
}

export default {
  async fetch(request) {
    const url = new URL(request.url);
    const pathname = decodedPathname(url.pathname);
    if (pathname == null) return fetch(request);
    const target = redirectTarget(pathname, aliases);
    if (target == null) return fetch(request);
    url.pathname = target;
    return Response.redirect(url.toString(), 301);
  }
};
