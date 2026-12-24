import { decodedPathname, encodePath, redirectTarget } from "./rewrite.js";
import aliases from "./collection-aliases.json";

export default {
  async fetch(request) {
    const url = new URL(request.url);
    const pathname = decodedPathname(url.pathname);
    if (pathname == null) return fetch(request);
    const target = redirectTarget(pathname, aliases);
    if (target == null) return fetch(request);
    url.pathname = encodePath(target);
    return Response.redirect(url.toString(), 301);
  }
};
