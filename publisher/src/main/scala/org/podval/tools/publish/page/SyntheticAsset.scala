package org.podval.tools.publish.page

import org.podval.tools.publish.path.Path
import org.podval.tools.publish.site.Site

abstract class SyntheticAsset(
  site: Site, 
  path: Path
) extends Asset(
  site,
  path
) with PageWithContent
