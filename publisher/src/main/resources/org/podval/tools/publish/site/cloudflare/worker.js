import { redirectTarget } from "./rewrite.js";
import aliases from "./collection-aliases.json";

export default {
  async fetch(request) {
    const url = new URL(request.url);
    const target = redirectTarget(url.pathname, aliases);
    if (target == null) return fetch(request);
    url.pathname = target;
    return Response.redirect(url.toString(), 301);
  }
};
