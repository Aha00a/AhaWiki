// The names of the places on one of Google's maps, as app/views/Wiki/map.scala.html draws a #!Map and
// a #!Query with `view map`: which of them are written, and in what colour.
//
// Google's API writes every marker's name, wherever it falls. On a map of 213 restaurants, most of
// them in one city, that was names on names at first sight, a yellow smear; and a name had the colour
// of its dot's rim, 2.1:1 on white for a middling score and 1.5:1 for none. Since 2026-12-26 a name is
// written where it lies on no other name and on no better place's dot, the best places first, so
// zooming in brings out more of them. It is in its dot's hue, darkened until it can be read, with a
// white rim round the letters for whatever Google has drawn there (.mapPlaceName, interpreter.less).
// A place whose name has no room still says it when it is pointed at or pressed.
(function () {
    'use strict';

    const font = 'bold 14px Roboto, Arial, sans-serif';     // what the API writes a marker's label in
    const nameHeight = 16;
    const between = 3;                                      // px kept free at each end of a name
    const white = [255, 255, 255];
    const textRatio = 4.5;                                  // WCAG 1.4.3

    const crossing = (a, b) => a.left < b.right && b.left < a.right && a.top < b.bottom && b.top < a.bottom;
    const boxAround = (x, y, halfWidth, halfHeight) => ({ left: x - halfWidth, right: x + halfWidth, top: y - halfHeight, bottom: y + halfHeight });

    /**
     * For each of `places`, the best first, whether its name is written. A place is the middle of its
     * dot (x, y) and the dot's radius, how far under that middle its name is (drop), and the name's
     * width, all in px.
     */
    function withRoom(places) {
        const written = [];
        const betterDots = [];
        return places.map((place) => {
            const name = boxAround(place.x, place.y + place.drop, place.width / 2 + between, nameHeight / 2);
            const free = !written.some((other) => crossing(name, other)) && !betterDots.some((dot) => crossing(name, dot));
            if (free) written.push(name);
            betterDots.push(boxAround(place.x, place.y, place.radius, place.radius));
            return free;
        });
    }

    /**
     * What writes the names on `map`, now and whenever its zoom changes: a function to be given the
     * places drawn on it, { marker, icon, label, rank } each -- the marker without its label, the
     * icon and the label as the API takes them, and where the place comes in the order names are
     * written in. A better place's dot and name are drawn over a lesser one's.
     */
    function nameWriter(map) {
        const ctx = document.createElement('canvas').getContext('2d');
        let places = [];

        function write() {
            const projection = map.getProjection();
            if (!projection) return;        // the map is not set up yet; projection_changed says when
            const zoom = Math.pow(2, map.getZoom());
            const room = withRoom(places.map(({ marker, icon, width }) => {
                const at = projection.fromLatLngToPoint(marker.getPosition());
                return { x: at.x * zoom, y: at.y * zoom, radius: icon.scale, drop: icon.scale * icon.labelOrigin.y, width };
            }));
            places.forEach((place, i) => {
                if (place.written === room[i]) return;
                place.written = room[i];
                place.marker.setLabel(room[i] ? place.label : null);
            });
        }
        map.addListener('projection_changed', write);
        map.addListener('zoom_changed', write);

        return (drawn) => {
            ctx.font = font;
            places = drawn.slice().sort((a, b) => a.rank - b.rank).map(({ marker, icon, label }, i) => {
                marker.setZIndex(drawn.length - i);
                const color = window.AhaWiki.Color.forBackgrounds(label.color, [white], textRatio);
                return { marker, icon, width: ctx.measureText(label.text).width, label: Object.assign({}, label, { color, className: 'mapPlaceName' }) };
            });
            write();
        };
    }

    window.AhaWiki = window.AhaWiki || {};
    window.AhaWiki.Map = { withRoom, nameWriter };
})();
