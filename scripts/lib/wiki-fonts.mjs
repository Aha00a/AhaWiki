// The wiki's fonts as a tool that draws its pages should have them: font-display: block in place of
// optional, so that a page is drawn in the fonts a reader sees from the second page on.
//
// fonts.css (scripts/vendor.mjs) gives every face font-display: optional: a font that has not come
// by the time the text is first drawn is not used on that page, and the text stays in the next
// font of the list the machine has (wiki page Dev Less, «글꼴»). For a tool that opens pages, that
// made the fonts a matter of chance.
//
//  - A harness is a page's first load. From 2026-12-20, when the list came to begin with
//    Pretendard, the harnesses were drawn in Pretendard on the machine they were written on, which
//    has it installed, and in system-ui on the CI runner -- wider, so that two checks of where a
//    line breaks failed there alone (scripts/harnesses.mjs).
//  - A sweep opens the pages of a site one after another in one profile. On 2026-12-21, of five
//    ahawiki.net pages so opened, the first had its text in that machine's installed Pretendard and
//    its code in Consolas and GulimChe, and the third its text and code in the web fonts, from the
//    cache. And a stylesheet compare-stylesheets swapped in after the page was drawn never had a
//    font it newly needed, since asked for after the first drawing it was too late to be used.
//
// Blocking, the text waits for its font, up to some three seconds, and is drawn in it.

/** Where every page links the wiki's fonts from. */
export const fontsCssPath = '/public/vendor/fonts/fonts.css';

/** `fonts.css` with its faces blocking. */
export function blockingFonts(css) {
  return css.replace(/font-display: optional;/g, 'font-display: block;');
}

/** Whether `url` is the wiki's fonts.css, with or without its version query. */
export function isFontsCss(url) {
  return new URL(url).pathname === fontsCssPath;
}

/**
 * Has the pages `browser` opens on `origin` get its fonts.css with blocking faces: the response is
 * held, and answered with its own text rewritten. Only that file is held. A tool that already
 * answers the site's requests itself -- click-sweep's --through and --checkout -- rewrites the file
 * in its own answer instead, since Chrome holds requests by one list of patterns at a time.
 */
export async function holdFontsBlocking(browser, origin) {
  await browser.send('Fetch.enable', { patterns: [{ urlPattern: `${origin}${fontsCssPath}*`, requestStage: 'Response' }] });
  const answered = new Set();
  setInterval(() => {
    for (const event of browser.events) {
      if (event.method !== 'Fetch.requestPaused' || answered.has(event.params.requestId)) continue;
      const { requestId, responseStatusCode } = event.params;
      answered.add(requestId);
      browser.send('Fetch.getResponseBody', { requestId }).then((got) => {
        if (responseStatusCode !== 200 || !got.result) return browser.send('Fetch.continueRequest', { requestId });
        const text = got.result.base64Encoded ? Buffer.from(got.result.body, 'base64').toString('utf8') : got.result.body;
        return browser.send('Fetch.fulfillRequest', {
          requestId, responseCode: 200,
          responseHeaders: [{ name: 'Content-Type', value: 'text/css; charset=utf-8' }],
          body: Buffer.from(blockingFonts(text)).toString('base64'),
        });
      });
    }
  }, 10).unref();
}
