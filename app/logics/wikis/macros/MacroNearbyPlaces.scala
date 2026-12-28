package logics.wikis.macros

import logics.wikis.interpreters.InterpreterQuery
import models.ContextWikiPage

/**
 * A small map of the place a page is of, with the places near it: `[[NearbyPlaces]]`, which nobody has
 * to write -- the view puts it under every page that says where it is, in its See Also
 * (`Wiki.getAhaMarkAdditionalInfo`, since 2026-12-28). Nothing for a page that is nowhere the map knows.
 *
 * What is near, how many of them and how the map is drawn are InterpreterQuery.nearby's: the map is a
 * `#!Query` drawn as one, of the pages of places.
 */
object MacroNearbyPlaces extends TraitMacro {
  override def isBlock: Boolean = true

  override def toHtmlString(argument: String)(implicit wikiContext: ContextWikiPage): String = InterpreterQuery.nearby(wikiContext.name)
}
