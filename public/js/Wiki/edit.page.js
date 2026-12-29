const AhaWikiEditConfig = window.AhaWikiEditConfig || {};
AhaWikiEditConfig.api = AhaWikiEditConfig.api || {};

// The screen's words in the reader's language, from logics.EditScreen through the template. A
// key it lacks comes back as itself rather than as nothing, so a missing one shows where it is;
// test/ahawiki.screen-text.test.mjs fails on it before that.
function editText(key) {
    const text = AhaWikiEditConfig.text && AhaWikiEditConfig.text[key];
    return text != null ? text : key;
}

        function adjustEditorLayoutHeight() {
            var windowInnerHeight = $(window).innerHeight();
            // jQuery 3 answers undefined for an empty set where 1.12 answered null, which the
            // subtraction below read as 0. Without a flash message the heights became NaN and were
            // never set, so the preview grew to its whole length (2026-11-01 to 11-12).
            var flashInnerHeight = $('.flash').innerHeight() || 0;
            var draftNoteHeight = $('.editDraft').outerHeight(true) || 0;
            var baseColumnHeight = Math.max(280, windowInnerHeight - flashInnerHeight - draftNoteHeight - 300);

            var leftFixedHeight = ($('.left > .toolbar').outerHeight(true) || 0) +
                ($('.left > .editHelp').outerHeight(true) || 0) +
                ($('.left > .editorAdditional').outerHeight(true) || 0) +
                ($('.left > .attachmentList').outerHeight(true) || 0);
            var rightFixedHeight = ($('.right > .toolbar').outerHeight(true) || 0) +
                ($('.right > .previewAdditional').outerHeight(true) || 0);

            var editorHeight = Math.max(220, baseColumnHeight - leftFixedHeight - 9);
            var previewHeight = Math.max(220, baseColumnHeight - rightFixedHeight);

            $('.previewPane').css({ height: previewHeight, overflowY: 'auto'});
            $("[name=text]").css({ height: editorHeight });
            if (window.AhaWikiCodeMirrorEditor) {
                window.AhaWikiCodeMirrorEditor.setSize(null, editorHeight);
            }

            const tableBodyHeight = editorHeight;
            $('.tableInlineEditorBody').css({ height: Math.max(120, tableBodyHeight) });

            var leftTotalHeight = $('.left').outerHeight();
            var rightTotalHeight = $('.right').outerHeight();
            if (leftTotalHeight && rightTotalHeight) {
                if (leftTotalHeight < rightTotalHeight) {
                    var editorDelta = rightTotalHeight - leftTotalHeight;
                    var nextEditorHeight = editorHeight + editorDelta;
                    $("[name=text]").css({ height: nextEditorHeight });
                    if (window.AhaWikiCodeMirrorEditor) {
                        window.AhaWikiCodeMirrorEditor.setSize(null, nextEditorHeight);
                    }
                    $('.tableInlineEditorBody').css({ height: Math.max(120, nextEditorHeight) });
                } else if (rightTotalHeight < leftTotalHeight) {
                    var previewDelta = leftTotalHeight - rightTotalHeight;
                    $('.previewPane').css({ height: previewHeight + previewDelta, overflowY: 'auto'});
                }
            }

            if (typeof window.AhaWikiSyncPreviewScrollNow === 'function') {
                window.AhaWikiSyncPreviewScrollNow();
            }
        }

        // The preview's folds (AhaWiki.Fold.js): `==>` drawn folded, and a button on every heading,
        // as on the page. The preview is drawn again on every edit, so what the reader folded or
        // opened in it is kept here between drawings, and the section the cursor is in is held open
        // while the preview follows the cursor (scrollPreviewToCurrentLine). Until 2026-12-20 the
        // preview had no folds at all: js.js sets them up when a page loads, and the preview comes
        // after.
        const previewFoldMemory = {};
        let previewFolds = null;

        // The lines of a text, and how many of them are the `#!` lines it begins with. The server
        // takes those off before it draws the text, and the preview counts its lines from after them.
        // Which lines they are is said by models.PageContent, and here again because the preview does
        // not tell; test/manual/heading-fold/ draws a text with two and fails when the two part.
        function countLines(text) {
            const directives = /^(?:\n(?=#!))?(?:#![^\n]*\n)*/.exec(text)[0];
            return { all: text.split('\n').length, directives: directives.split('\n').length - 1 };
        }
        // Those of the text that the preview now in the pane was drawn from.
        let previewLines = countLines('');

        function preview() {
            if (window.AhaWikiCodeMirrorEditor)
                window.AhaWikiCodeMirrorEditor.save();
            let previewText = $('textarea[name=text]').val();
            const linesSent = countLines(previewText);
            if ($('#ganttInlineEditor').hasClass('visible')) {
                const lines = previewText.split('\n');
                const shebangLine = (lines[0] || '').trim();
                if (/^#!gantt/i.test(shebangLine)) {
                    const sectionIdx = lines.findIndex((l, i) => i > 0 && /^={1,6}[\s=]/.test(l.trim()));
                    if (sectionIdx !== -1) previewText = lines.slice(0, sectionIdx).join('\n');
                }
            }
            $.post('/preview', {
                csrfToken: $('[name=csrfToken]').val(),
                name: AhaWikiEditConfig.pageName,
                text: previewText,
                lineStart: $('input[name=lineStart]').val(),
                lineEnd: $('input[name=lineEnd]').val()
            }, function (data, textStatus, jqXHR) {
                var $previewPane = $('.previewPane');
                $previewPane.html(data);
                previewLines = linesSent;
                if (window.AhaWiki && window.AhaWiki.Fold) previewFolds = window.AhaWiki.Fold.init($previewPane[0], { memory: previewFoldMemory });
                window.AhaWiki.Mermaid.renderAll();
                if (window.AhaWiki && window.AhaWiki.Gantt) window.AhaWiki.Gantt.initAll($previewPane[0]);
                if (window.AhaWiki && window.AhaWiki.Kanban) window.AhaWiki.Kanban.initAll($previewPane[0]);
                if (window.AhaWiki && window.AhaWiki.Graph) window.AhaWiki.Graph.initAll($previewPane[0]);
                if (window.AhaWiki && window.AhaWiki.PageMap) window.AhaWiki.PageMap.initAll($previewPane[0]);
                if (window.AhaWiki && window.AhaWiki.Map) window.AhaWiki.Map.initAll($previewPane[0]);
                adjustEditorLayoutHeight();
                AhaWiki.DomUtil.markOverflowingPages($previewPane[0]);
            });
        }

        function initPagePermissionControls() {
            $('.pagePermissionControl').each(function () {
                const $control = $(this);
                const $toggle = $control.find('.pagePermissionToggle').first();
                const $details = $control.find('.pagePermissionSummary').first();
                const $icon = $toggle.find('i').first();
                if (!$toggle.length || !$details.length)
                    return;

                function setExpanded(expanded) {
                    const label = expanded ? editText('permission.hide') : editText('permission.show');
                    $toggle
                        .attr('aria-expanded', expanded ? 'true' : 'false')
                        .attr('aria-label', label)
                        .attr('title', label);
                    $icon
                        .toggleClass('fa-chevron-down', expanded)
                        .toggleClass('fa-chevron-right', !expanded);
                    $details.prop('hidden', !expanded);
                    $control.toggleClass('pagePermissionExpanded', expanded);
                    setTimeout(adjustEditorLayoutHeight, 0);
                }

                $toggle.on('click', function () {
                    setExpanded($toggle.attr('aria-expanded') !== 'true');
                });
                setExpanded($toggle.attr('aria-expanded') === 'true');
            });
        }

        var timer;
        $(function(){
            const $editHelp = $('.editHelp');
            const editHelpElement = $editHelp.get(0);
            if (editHelpElement) {
                editHelpElement.addEventListener('toggle', function () {
                    setTimeout(adjustEditorLayoutHeight, 0);
                });
                const openAttributeObserver = new MutationObserver(function () {
                    setTimeout(adjustEditorLayoutHeight, 0);
                });
                openAttributeObserver.observe(editHelpElement, { attributes: true, attributeFilter: ['open'] });
            }
            initPagePermissionControls();
            $(window).on('resize', adjustEditorLayoutHeight);
            adjustEditorLayoutHeight();

            $.fn.insertAtCaret = function(myValue) {
                return this.each(function() {
                    var me = this;
                    if (document.selection) { // IE
                        me.focus();
                        sel = document.selection.createRange();
                        sel.text = myValue;
                        me.focus();
                    } else if (me.selectionStart || me.selectionStart == '0') { // Real browsers
                        var startPos = me.selectionStart, endPos = me.selectionEnd, scrollTop = me.scrollTop;
                        me.value = me.value.substring(0, startPos) + myValue + me.value.substring(endPos, me.value.length);
                        me.focus();
                        me.selectionStart = startPos + myValue.length;
                        me.selectionEnd = startPos + myValue.length;
                        me.scrollTop = scrollTop;
                    } else {
                        me.value += myValue;
                        me.focus();
                    }
                });
            };

            const $textarea = $('textarea[name=text]');
            let editor;
            const $uploadInput = $('#attachmentUploadInput');
            const $attachmentList = $('#attachmentList');
            const $uploadDragOverlay = $('#uploadDragOverlay');
            const $macroAutocomplete = $('<div id="macroAutocomplete" class="macroAutocomplete"></div>').appendTo('body');
            const $tableInlineEditor = $('#tableInlineEditor');
            const $tableInlineEditorGrid = $('#tableInlineEditorGrid');
            const $tableInlineOption = $('#tableInlineOption');
            let tableInlineAutoApplyTimer = null;
            let tableInlineCursor = { row: 0, col: 0 };
            const $ganttInlineEditor = $('#ganttInlineEditor');
            const $ganttInlineEditorGrid = $('#ganttInlineEditorGrid');
            let ganttAutoApplyTimer = null;
            let ganttCursor = { row: 0, col: 0 };
            let ganttSelectedRows = new Set();
            let ganttLastClickedRow = -1;
            let ganttDragState = null;
            let ganttUndoStack = [];
            let ganttRedoStack = [];
            let ganttInputHistoryTimer = null;
            let ganttInputSnapshot = null;
            let ganttRestoringHistory = false;
            const GANTT_COL_NAME = 0, GANTT_COL_START = 1, GANTT_COL_EST = 2, GANTT_COL_PROGRESS = 3, GANTT_COL_COUNT = 4;
            const GANTT_HISTORY_LIMIT = 100;

            // Where the rows end of a table block whose first row is line `from`: at the line that
            // closes it, or at the text's end while nothing closes it yet. Nowhere (-1) when text
            // goes on after the closing line: that is more than a table, and is edited as text.
            // Until 2026-12-30 only the text's last line was asked whether it closes the block, so
            // with anything after it -- an empty line too -- the closing line and the rest were
            // rows, and an edit in the grid wrote them back as rows. #!gantt keeps what follows its
            // block and opens its grid all the same (detectGanttBlock): a page of one has sections
            // after it.
            function tableRowsEnd(lines, from) {
                const closing = lines.findIndex((line, i) => i >= from && line.trim() === ']]]');
                if (closing === -1)
                    return lines.length;
                return lines.slice(closing + 1).every(line => !line.trim()) ? closing : -1;
            }

            function detectTableBlock(value) {
                const lines = value.split('\n');
                if (!lines.length)
                    return null;
                const firstLine = (lines[0] || '').trim();
                const inlineWrappedMatch = firstLine.match(/^\[\[\[#!table(?:\s+(.+))?$/i);
                if (inlineWrappedMatch) {
                    // The option string is kept as typed; only the delimiter decision ignores case.
                    // Until 2026-11-03 the whole string was lowercased and written back, so one
                    // cell edited here turned `bar=Revenue` into `bar=revenue`.
                    const optionInline = (inlineWrappedMatch[1] || 'tsv').trim();
                    const delimiterInline = optionInline.toLowerCase().startsWith('csv') ? ',' : '\t';
                    const rowsEndInline = tableRowsEnd(lines, 1);
                    if (rowsEndInline === -1)
                        return null;
                    return {
                        delimiter: delimiterInline,
                        option: optionInline,
                        dataStartLineIndex: 1,
                        dataEndExclusiveLineIndex: rowsEndInline
                    };
                }
                const hasBlockWrapper = /^\[\[\[$/.test(firstLine);
                const shebangLineIndex = hasBlockWrapper ? 1 : 0;
                const shebang = (lines[shebangLineIndex] || '').trim();
                const match = shebang.match(/^#!table(?:\s+(.+))?$/i);
                if (!match)
                    return null;
                const option = (match[1] || 'tsv').trim();
                const delimiter = option.toLowerCase().startsWith('csv') ? ',' : '\t';
                // A page that is a table, `#!table` on its first line, is rows to its end.
                const rowsEnd = hasBlockWrapper ? tableRowsEnd(lines, shebangLineIndex + 1) : lines.length;
                if (rowsEnd === -1)
                    return null;
                return {
                    delimiter,
                    option,
                    dataStartLineIndex: shebangLineIndex + 1,
                    dataEndExclusiveLineIndex: rowsEnd
                };
            }

                function detectGanttBlock(value) {
                    const lines = value.split('\n');
                    if (!lines.length) return null;
                    const firstLine = (lines[0] || '').trim();
                    const inlineWrappedMatch = firstLine.match(/^\[\[\[#!gantt(?:\s+.*)?$/i);
                    if (inlineWrappedMatch) {
                        const closingIdx = lines.findIndex((l, i) => i > 0 && l.trim() === ']]]');
                        return { dataStartLineIndex: 1, dataEndExclusiveLineIndex: closingIdx !== -1 ? closingIdx : lines.length };
                    }
                    const hasBlockWrapper = /^\[\[\[$/.test(firstLine);
                    const shebangLineIndex = hasBlockWrapper ? 1 : 0;
                    const shebang = (lines[shebangLineIndex] || '').trim();
                    if (!/^#!gantt(?:\s+.*)?$/i.test(shebang)) return null;
                    if (hasBlockWrapper) {
                        const closingIdx = lines.findIndex((l, i) => i > shebangLineIndex && l.trim() === ']]]');
                        return { dataStartLineIndex: shebangLineIndex + 1, dataEndExclusiveLineIndex: closingIdx !== -1 ? closingIdx : lines.length };
                    }
                    // #!gantt 전용 페이지: 섹션 헤더(==)를 데이터 끝으로 인식
                    const sectionIdx = lines.findIndex((l, i) => i > shebangLineIndex && /^={1,6}[\s=]/.test(l.trim()));
                    return { dataStartLineIndex: shebangLineIndex + 1, dataEndExclusiveLineIndex: sectionIdx !== -1 ? sectionIdx : lines.length };
                }

            function parseCells(value, tableInfo) {
                const lines = value.split('\n');
                return lines
                    .slice(tableInfo.dataStartLineIndex, tableInfo.dataEndExclusiveLineIndex)
                    .map(line => line.split(tableInfo.delimiter));
            }

            function showStandardEditor() {
                const cm = window.AhaWikiCodeMirrorEditor;
                if (cm && cm.getWrapperElement) {
                    $(cm.getWrapperElement()).show();
                    $textarea.hide();
                } else {
                    $textarea.show();
                }
            }

            function hideStandardEditor() {
                const cm = window.AhaWikiCodeMirrorEditor;
                if (cm && cm.getWrapperElement) {
                    $(cm.getWrapperElement()).hide();
                    $textarea.hide();
                } else {
                    $textarea.hide();
                }
            }
            // A cell's text goes into a quoted attribute, its quotes escaped too: until 2026-11-21 they
            // were not, and a cell lost what followed its first quote (wiki page Dev Editor).
            function renderTableGrid($grid, rows) {
                const maxCol = Math.max(1, ...rows.map(r => r.length));
                const html = rows.map((row, rIdx) => {
                    const tds = Array.from({length: maxCol}).map((_, cIdx) => `<td><input type="text" data-r="${rIdx}" data-c="${cIdx}" value="${window.AhaWiki.DomUtil.escapeHtml(row[cIdx])}"></td>`).join('');
                    return `<tr>${tds}</tr>`;
                }).join('');
                $grid.html(html || '<tr><td><input type="text" data-r="0" data-c="0" value=""></td></tr>');
                focusTableCell(tableInlineCursor.row, tableInlineCursor.col, false);
            }
            function getGridSize() {
                const rowCount = $tableInlineEditorGrid.find('tr').length;
                const colCount = Math.max(1, $tableInlineEditorGrid.find('tr').first().find('input').length || 1);
                return { rowCount, colCount };
            }
            function focusTableCell(row, col, withFocus) {
                const size = getGridSize();
                if (!size.rowCount)
                    return null;
                const nextRow = Math.max(0, Math.min(row, size.rowCount - 1));
                const nextCol = Math.max(0, Math.min(col, size.colCount - 1));
                tableInlineCursor = { row: nextRow, col: nextCol };
                $tableInlineEditorGrid.find('input').removeClass('tableInlineEditorCellActive');
                const $target = $tableInlineEditorGrid.find(`input[data-r="${nextRow}"][data-c="${nextCol}"]`);
                $target.addClass('tableInlineEditorCellActive');
                if (withFocus && $target.length) {
                    $target.trigger('focus');
                    const value = $target.val();
                    $target[0].setSelectionRange(value.length, value.length);
                }
                return $target;
            }
            function gridAsMatrix() {
                const matrix = [];
                $tableInlineEditorGrid.find('tr').each(function () {
                    const cols = [];
                    $(this).find('input').each(function () { cols.push($(this).val()); });
                    matrix.push(cols);
                });
                return matrix.length ? matrix : [['']];
            }
            function rerenderWithCursor(rows, row, col, withFocus) {
                tableInlineCursor = { row, col };
                renderTableGrid($tableInlineEditorGrid, rows);
                focusTableCell(row, col, withFocus);
                scheduleInlineAutoApply();
            }

            // What is in the editor, and putting a whole new text there: CodeMirror, or the textarea
            // where it did not load. The preview and the unsaved text (edit.draft.js) listen for the
            // events. Written out at each of the grids' five uses until 2026-12-27.
            function readSource() {
                const cm = getEditor();
                return cm ? cm.getValue() : $textarea.val();
            }
            function writeSource(text) {
                const cm = getEditor();
                if (cm) {
                    cm.setValue(text);
                    cm.save();
                } else {
                    $textarea.val(text);
                }
                $textarea.trigger('input').trigger('change');
            }

            // What goes between the text and a grid: a link in the line over a section or a block
            // opened by its Edit link, a button over the editor where a whole page is. It is there
            // only where a press does something: over a grid, back to its text, and over text a
            // grid opens, to that grid. The template writes it hidden and without words. From
            // 2026-05-11, the day it came, to 2026-12-29 the template wrote the link over every
            // section as «Switch to Table Editor», and over plain text a press did nothing; each
            // grid wrote the link's words as it opened and closed. A whole page had none until
            // 2026-12-30: a page that is a table opened in the grid with no way to its text, and a
            // #!gantt page had a button of its own for the way back, which stayed over text that
            // was a gantt block no more.
            const $gridSwitch = $('.toggleTableEditor');
            function showGridSwitch() {
                if (!$gridSwitch.length)
                    return;
                const isGridOpen = $tableInlineEditor.hasClass('visible') || $ganttInlineEditor.hasClass('visible');
                const src = isGridOpen ? '' : readSource();
                const words = isGridOpen ? editText('switchToRaw')
                    : detectGanttBlock(src) ? editText('switchToGantt')
                    : detectTableBlock(src) ? editText('switchToTable')
                    : null;
                if (words)
                    $gridSwitch.text(words);
                $gridSwitch.prop('hidden', !words);
            }

            // A block is edited in the grid of its kind. Text that is neither stays as it is.
            function openGrid() {
                return openInlineGanttEditor() || openInlineTableEditor();
            }
            function closeGrid() {
                if ($tableInlineEditor.hasClass('visible'))
                    closeInlineTableEditor();
                else if ($ganttInlineEditor.hasClass('visible'))
                    closeInlineGanttEditor();
                else
                    return false;
                return true;
            }

            function openInlineTableEditor() {
                const src = readSource();
                const table = detectTableBlock(src);
                if (!table)
                    return false;
                $tableInlineOption.val(table.option || 'tsv');
                renderTableGrid($tableInlineEditorGrid, parseCells(src, table));
                focusTableCell(0, 0, false);
                $tableInlineEditor.addClass('visible');
                hideStandardEditor();
                $('.toolbarTableOnly').hide();
                showGridSwitch();
                return true;
            }
            function closeInlineTableEditor() {
                if (tableInlineAutoApplyTimer) {
                    clearTimeout(tableInlineAutoApplyTimer);
                    tableInlineAutoApplyTimer = null;
                }
                applyTableBlockEditor();
                syncEditorToTextarea();
                $tableInlineEditor.removeClass('visible');
                showStandardEditor();
                $('.toolbarTableOnly').show();
                showGridSwitch();
            }

            function parseGanttSource(src) {
                const block = detectGanttBlock(src);
                if (!block) return [];
                return src.split('\n')
                    .slice(block.dataStartLineIndex, block.dataEndExclusiveLineIndex)
                    .map(line => {
                        if (!line.trim()) return null;
                        const cols = line.split('\t');
                        let depth = 0, name = '', nameIdx = -1;
                        for (let i = 0; i < cols.length; i++) {
                            if (cols[i].trim() !== '') { depth = i; name = cols[i].trim(); nameIdx = i; break; }
                        }
                        if (nameIdx === -1) return null;
                        const rest = [];
                        for (let j = nameIdx + 1; j < cols.length; j++) {
                            const v = cols[j].trim();
                            if (v) rest.push(v);
                        }
                        let est = '', startOrRef = '', progress = '';
                        if (rest.length > 0 && /^\d+%$/.test(rest[rest.length - 1])) progress = rest.pop().slice(0, -1);
                        if (rest.length > 0 && /^\d+$/.test(rest[rest.length - 1])) est = rest.pop();
                        if (rest.length > 0) startOrRef = rest[rest.length - 1];
                        return { depth, name, startOrRef, est, progress };
                    })
                    .filter(r => r !== null);
            }

            function renderGanttGrid(rows) {
                if (!rows.length) rows = [{ depth: 0, name: '', startOrRef: '', est: '', progress: '' }];
                const html = rows.map((row, rIdx) => {
                    const paddingLeft = row.depth * 20 + 6;
                    const isSelected = ganttSelectedRows.has(rIdx);
                    const rowNumTd = `<td class="ganttRowNum${isSelected ? ' ganttRowNumSelected' : ''}" data-r="${rIdx}">${rIdx + 1}</td>`;
                    const nameTd = `<td><input class="ganttNameInput" type="text" data-r="${rIdx}" data-c="${GANTT_COL_NAME}" style="padding-left:${paddingLeft}px" value="${window.AhaWiki.DomUtil.escapeHtml(row.name)}" placeholder="Task name"></td>`;
                    const startTd = `<td><input class="ganttStartOrRefInput" type="text" data-r="${rIdx}" data-c="${GANTT_COL_START}" value="${window.AhaWiki.DomUtil.escapeHtml(row.startOrRef)}" placeholder="YYYY-MM-DD or ref"></td>`;
                    const estTd = `<td><input class="ganttEstInput" type="number" min="0" data-r="${rIdx}" data-c="${GANTT_COL_EST}" value="${window.AhaWiki.DomUtil.escapeHtml(row.est)}" placeholder="days"></td>`;
                    const progressTd = `<td><input class="ganttProgressInput" type="number" min="0" max="100" data-r="${rIdx}" data-c="${GANTT_COL_PROGRESS}" value="${window.AhaWiki.DomUtil.escapeHtml(row.progress)}" placeholder="%"></td>`;
                    return `<tr data-r="${rIdx}" data-depth="${row.depth}"${isSelected ? ' class="ganttRowSelected"' : ''}>${rowNumTd}${nameTd}${startTd}${estTd}${progressTd}</tr>`;
                }).join('');
                $ganttInlineEditorGrid.html(html);
                focusGanttCell(ganttCursor.row, ganttCursor.col, false);
            }

            function scrollPreviewToGanttRow(rowIdx) {
                const taskName = ($ganttInlineEditorGrid.find(`input[data-r="${rowIdx}"][data-c="${GANTT_COL_NAME}"]`).val() || '').replace(/#\w+$/, '').trim();
                const previewPane = document.querySelector('.previewPane');
                if (!previewPane) return;
                const bodyCell = previewPane.querySelector('.gantt-body-cell');
                if (!bodyCell) return;
                if (!taskName || taskName.startsWith('#!')) {
                    // directive 행(#!var 등)은 preview에 표시되지 않으므로 간트 상단으로 리셋
                    bodyCell.scrollTop = 0;
                    return;
                }
                const labels = previewPane.querySelectorAll('.gantt-label');
                const svgNS = 'http://www.w3.org/2000/svg';
                for (let i = 0; i < labels.length; i++) {
                    if (labels[i].textContent.trim() === taskName) {
                        const y = parseFloat(labels[i].getAttribute('y') || '0');
                        const rowTop = Math.max(0, y - 16);
                        bodyCell.scrollTop = Math.max(0, rowTop - bodyCell.clientHeight / 2 + 12);
                        // ly = rowY + ROW_H/2 + 4 (ROW_H=32), so rowY = y - 20
                        const rowY = y - 20;
                        ['.gantt-labels-svg', '.gantt-body-svg'].forEach(function(sel) {
                            const svg = previewPane.querySelector(sel);
                            if (!svg) return;
                            const prev = svg.querySelector('.gantt-row-blink-overlay');
                            if (prev) prev.remove();
                            const blinkRect = document.createElementNS(svgNS, 'rect');
                            blinkRect.setAttribute('x', '0');
                            blinkRect.setAttribute('y', String(rowY));
                            blinkRect.setAttribute('width', '100%');
                            blinkRect.setAttribute('height', '32');
                            blinkRect.classList.add('gantt-row-blink-overlay');
                            svg.appendChild(blinkRect);
                        });
                        break;
                    }
                }
            }

            function focusGanttCell(row, col, withFocus) {
                const rowCount = $ganttInlineEditorGrid.find('tr').length;
                if (!rowCount) return null;
                const nextRow = Math.max(0, Math.min(row, rowCount - 1));
                const nextCol = Math.max(0, Math.min(col, GANTT_COL_COUNT - 1));
                ganttCursor = { row: nextRow, col: nextCol };
                $ganttInlineEditorGrid.find('tr').removeClass('ganttRowCurrent');
                $ganttInlineEditorGrid.find(`tr[data-r="${nextRow}"]`).addClass('ganttRowCurrent');
                $ganttInlineEditorGrid.find('input').removeClass('tableInlineEditorCellActive');
                const $target = $ganttInlineEditorGrid.find(`input[data-r="${nextRow}"][data-c="${nextCol}"]`);
                $target.addClass('tableInlineEditorCellActive');
                if (withFocus && $target.length) {
                    $target.trigger('focus');
                    const val = $target.val();
                    if ($target[0].type !== 'number') $target[0].setSelectionRange(val.length, val.length);
                }
                scrollPreviewToGanttRow(nextRow);
                return $target;
            }

            function ganttGridAsRows() {
                const rows = [];
                $ganttInlineEditorGrid.find('tr').each(function () {
                    const depth = parseInt($(this).attr('data-depth'), 10) || 0;
                    const name = $(this).find(`input[data-c="${GANTT_COL_NAME}"]`).val() || '';
                    const startOrRef = $(this).find(`input[data-c="${GANTT_COL_START}"]`).val() || '';
                    const est = $(this).find(`input[data-c="${GANTT_COL_EST}"]`).val() || '';
                    const progress = $(this).find(`input[data-c="${GANTT_COL_PROGRESS}"]`).val() || '';
                    rows.push({ depth, name, startOrRef, est, progress });
                });
                return rows.length ? rows : [{ depth: 0, name: '', startOrRef: '', est: '', progress: '' }];
            }

            function serializeGanttRow(row) {
                let line = '\t'.repeat(row.depth) + row.name;
                if (row.startOrRef) line += '\t' + row.startOrRef;
                if (row.est) line += '\t' + row.est;
                if (row.progress) line += '\t' + row.progress + '%';
                return line;
            }

            function cloneGanttRows(rows) {
                return rows.map(row => ({
                    depth: parseInt(row.depth, 10) || 0,
                    name: row.name || '',
                    startOrRef: row.startOrRef || '',
                    est: row.est || '',
                    progress: row.progress || ''
                }));
            }

            function ganttRowsEqual(a, b) {
                if (!a || !b || a.length !== b.length) return false;
                for (let i = 0; i < a.length; i++) {
                    if ((parseInt(a[i].depth, 10) || 0) !== (parseInt(b[i].depth, 10) || 0)) return false;
                    if ((a[i].name || '') !== (b[i].name || '')) return false;
                    if ((a[i].startOrRef || '') !== (b[i].startOrRef || '')) return false;
                    if ((a[i].est || '') !== (b[i].est || '')) return false;
                    if ((a[i].progress || '') !== (b[i].progress || '')) return false;
                }
                return true;
            }

            function cloneGanttSnapshot(snapshot) {
                return {
                    rows: cloneGanttRows(snapshot.rows),
                    cursor: {
                        row: snapshot.cursor ? snapshot.cursor.row : 0,
                        col: snapshot.cursor ? snapshot.cursor.col : 0
                    },
                    selectedRows: (snapshot.selectedRows || []).slice(),
                    lastClickedRow: typeof snapshot.lastClickedRow === 'number' ? snapshot.lastClickedRow : -1
                };
            }

            function makeGanttSnapshot(rows) {
                const snapshotRows = cloneGanttRows(rows || ganttGridAsRows());
                const maxRow = Math.max(0, snapshotRows.length - 1);
                return {
                    rows: snapshotRows,
                    cursor: {
                        row: Math.max(0, Math.min(ganttCursor.row || 0, maxRow)),
                        col: Math.max(0, Math.min(ganttCursor.col || 0, GANTT_COL_COUNT - 1))
                    },
                    selectedRows: Array.from(ganttSelectedRows)
                        .filter(row => row >= 0 && row < snapshotRows.length)
                        .sort((a, b) => a - b),
                    lastClickedRow: ganttLastClickedRow
                };
            }

            function hasPendingGanttInputChange() {
                return !!ganttInputSnapshot
                    && !ganttRestoringHistory
                    && !ganttRowsEqual(ganttInputSnapshot.rows, ganttGridAsRows());
            }

            function updateGanttHistoryButtons() {
                const hasPendingInputChange = hasPendingGanttInputChange();
                $('#ganttUndo').prop('disabled', ganttUndoStack.length === 0 && !hasPendingInputChange);
                $('#ganttRedo').prop('disabled', ganttRedoStack.length === 0 || hasPendingInputChange);
            }

            function pushGanttUndoSnapshot(snapshot) {
                if (!snapshot) return;
                const last = ganttUndoStack[ganttUndoStack.length - 1];
                if (last && ganttRowsEqual(last.rows, snapshot.rows)) return;
                ganttUndoStack.push(cloneGanttSnapshot(snapshot));
                if (ganttUndoStack.length > GANTT_HISTORY_LIMIT) ganttUndoStack.shift();
                ganttRedoStack = [];
                updateGanttHistoryButtons();
            }

            function clearGanttInputHistoryTimer() {
                if (ganttInputHistoryTimer) {
                    clearTimeout(ganttInputHistoryTimer);
                    ganttInputHistoryTimer = null;
                }
            }

            function commitPendingGanttInputHistory() {
                clearGanttInputHistoryTimer();
                if (!ganttInputSnapshot || ganttRestoringHistory) return;
                const currentRows = ganttGridAsRows();
                if (!ganttRowsEqual(ganttInputSnapshot.rows, currentRows)) {
                    pushGanttUndoSnapshot(ganttInputSnapshot);
                    ganttInputSnapshot = makeGanttSnapshot(currentRows);
                }
            }

            function scheduleGanttInputHistoryCommit() {
                clearGanttInputHistoryTimer();
                ganttInputHistoryTimer = setTimeout(commitPendingGanttInputHistory, 500);
            }

            function resetGanttHistory() {
                clearGanttInputHistoryTimer();
                ganttUndoStack = [];
                ganttRedoStack = [];
                ganttInputSnapshot = null;
                updateGanttHistoryButtons();
            }

            function restoreGanttSnapshot(snapshot) {
                if (!snapshot) return;
                ganttRestoringHistory = true;
                clearGanttInputHistoryTimer();
                ganttSelectedRows = new Set(snapshot.selectedRows || []);
                ganttLastClickedRow = typeof snapshot.lastClickedRow === 'number' ? snapshot.lastClickedRow : -1;
                ganttCursor = {
                    row: snapshot.cursor ? snapshot.cursor.row : 0,
                    col: snapshot.cursor ? snapshot.cursor.col : 0
                };
                renderGanttGrid(cloneGanttRows(snapshot.rows));
                focusGanttCell(ganttCursor.row, ganttCursor.col, true);
                applyGanttBlockEditor();
                ganttInputSnapshot = makeGanttSnapshot();
                ganttRestoringHistory = false;
                updateGanttHistoryButtons();
            }

            function undoGanttHistory() {
                commitPendingGanttInputHistory();
                if (!ganttUndoStack.length) return false;
                const current = makeGanttSnapshot();
                const previous = ganttUndoStack.pop();
                if (!ganttRowsEqual(current.rows, previous.rows)) {
                    ganttRedoStack.push(current);
                    if (ganttRedoStack.length > GANTT_HISTORY_LIMIT) ganttRedoStack.shift();
                }
                restoreGanttSnapshot(previous);
                return true;
            }

            function redoGanttHistory() {
                commitPendingGanttInputHistory();
                if (!ganttRedoStack.length) return false;
                const current = makeGanttSnapshot();
                const next = ganttRedoStack.pop();
                if (!ganttRowsEqual(current.rows, next.rows)) {
                    ganttUndoStack.push(current);
                    if (ganttUndoStack.length > GANTT_HISTORY_LIMIT) ganttUndoStack.shift();
                }
                restoreGanttSnapshot(next);
                return true;
            }

            function handleGanttHistoryShortcut(e) {
                const key = (e.key || '').toLowerCase();
                const commandKey = e.ctrlKey || e.metaKey;
                if (!commandKey || e.altKey) return false;
                if (key === 'z' && !e.shiftKey) {
                    e.preventDefault();
                    e.stopImmediatePropagation();
                    undoGanttHistory();
                    return true;
                }
                if (key === 'y' || (key === 'z' && e.shiftKey)) {
                    e.preventDefault();
                    e.stopImmediatePropagation();
                    redoGanttHistory();
                    return true;
                }
                return false;
            }

            function pushGanttHistoryIfRowsChanged(beforeSnapshot, nextRows) {
                if (!beforeSnapshot || ganttRestoringHistory) return false;
                if (ganttRowsEqual(beforeSnapshot.rows, nextRows)) return false;
                pushGanttUndoSnapshot(beforeSnapshot);
                return true;
            }

            function rerenderGanttWithCursor(rows, row, col, withFocus) {
                let beforeSnapshot = null;
                if (!ganttRestoringHistory) {
                    commitPendingGanttInputHistory();
                    beforeSnapshot = makeGanttSnapshot();
                }
                const nextRow = Math.max(0, Math.min(row, Math.max(0, rows.length - 1)));
                ganttSelectedRows = new Set([nextRow]);
                ganttLastClickedRow = nextRow;
                ganttCursor = { row: nextRow, col };
                renderGanttGrid(rows);
                focusGanttCell(nextRow, col, withFocus);
                if (pushGanttHistoryIfRowsChanged(beforeSnapshot, rows)) {
                    scheduleGanttAutoApply();
                }
            }

            function rerenderGanttWithSelection(rows, selectedIndices, row, col, withFocus) {
                let beforeSnapshot = null;
                if (!ganttRestoringHistory) {
                    commitPendingGanttInputHistory();
                    beforeSnapshot = makeGanttSnapshot();
                }
                const nextRows = rows.length ? rows : [{ depth: 0, name: '', startOrRef: '', est: '', progress: '' }];
                const nextRow = Math.max(0, Math.min(row, nextRows.length - 1));
                const nextSelectedIndices = selectedIndices
                    .filter(i => i >= 0 && i < nextRows.length)
                    .sort((a, b) => a - b);
                if (!nextSelectedIndices.length) nextSelectedIndices.push(nextRow);
                ganttSelectedRows = new Set(nextSelectedIndices);
                ganttLastClickedRow = nextSelectedIndices.includes(nextRow) ? nextRow : nextSelectedIndices[0];
                ganttCursor = { row: nextRow, col };
                renderGanttGrid(nextRows);
                focusGanttCell(nextRow, col, withFocus);
                if (pushGanttHistoryIfRowsChanged(beforeSnapshot, nextRows)) {
                    scheduleGanttAutoApply();
                }
            }

            function updateGanttRowSelection() {
                $ganttInlineEditorGrid.find('tr').each(function () {
                    const r = parseInt($(this).attr('data-r'), 10);
                    const selected = ganttSelectedRows.has(r);
                    $(this).toggleClass('ganttRowSelected', selected);
                    $(this).find('.ganttRowNum').toggleClass('ganttRowNumSelected', selected);
                });
            }

            function selectSingleGanttRow(row) {
                const rowCount = $ganttInlineEditorGrid.find('tr').length;
                if (!rowCount) return;
                const nextRow = Math.max(0, Math.min(row, rowCount - 1));
                ganttSelectedRows = new Set([nextRow]);
                ganttLastClickedRow = nextRow;
                updateGanttRowSelection();
            }

            function selectGanttRowRange(anchorRow, row) {
                const rowCount = $ganttInlineEditorGrid.find('tr').length;
                if (!rowCount) return;
                const anchor = Math.max(0, Math.min(anchorRow, rowCount - 1));
                const nextRow = Math.max(0, Math.min(row, rowCount - 1));
                const start = Math.min(anchor, nextRow);
                const end = Math.max(anchor, nextRow);
                ganttSelectedRows = new Set();
                for (let i = start; i <= end; i++) ganttSelectedRows.add(i);
                ganttLastClickedRow = anchor;
                updateGanttRowSelection();
            }

            function focusAndSelectGanttRow(row, col, withFocus) {
                selectSingleGanttRow(row);
                focusGanttCell(row, col, withFocus);
            }

            function focusAndSelectGanttRange(row, col, withFocus) {
                const anchor = ganttLastClickedRow >= 0 ? ganttLastClickedRow : ganttCursor.row;
                selectGanttRowRange(anchor, row);
                focusGanttCell(row, col, withFocus);
            }

            function updateGanttDragCursorState() {
                const isDragging = !!(ganttDragState && ganttDragState.moved);
                $ganttInlineEditor
                    .toggleClass('ganttSelectingRows', isDragging && ganttDragState.mode === 'select')
                    .toggleClass('ganttMovingRows', isDragging && ganttDragState.mode === 'move');
            }

            function clearGanttDragState() {
                ganttDragState = null;
                updateGanttDragCursorState();
            }

            function beginGanttRowPointerAction(row, col, e, withFocus) {
                if (ganttRestoringHistory) return;
                const nextCol = Math.max(0, Math.min(col, GANTT_COL_COUNT - 1));
                if (e.shiftKey && ganttLastClickedRow >= 0) {
                    const anchor = ganttLastClickedRow;
                    selectGanttRowRange(anchor, row);
                    ganttDragState = { mode: 'select', startRow: anchor, currentRow: row, moved: false };
                } else if (e.ctrlKey || e.metaKey) {
                    if (ganttSelectedRows.has(row)) { ganttSelectedRows.delete(row); } else { ganttSelectedRows.add(row); }
                    ganttLastClickedRow = row;
                    clearGanttDragState();
                    updateGanttRowSelection();
                } else {
                    const onSelected = ganttSelectedRows.has(row) && ganttSelectedRows.size > 0;
                    ganttDragState = { mode: onSelected ? 'move' : 'select', startRow: row, currentRow: row, moved: false };
                    if (onSelected) {
                        ganttLastClickedRow = row;
                    } else {
                        selectSingleGanttRow(row);
                    }
                }
                focusGanttCell(row, nextCol, withFocus);
            }

            function getGanttTargetRowIndices(rows) {
                if (!rows.length) return [];
                const cursorRow = Math.max(0, Math.min(ganttCursor.row, rows.length - 1));
                const selectedIndices = Array.from(ganttSelectedRows)
                    .filter(i => i >= 0 && i < rows.length)
                    .sort((a, b) => a - b);
                if (selectedIndices.length && selectedIndices.includes(cursorRow)) return selectedIndices;
                return [cursorRow];
            }

            function getGanttTargetRootIndices(rows) {
                const targetIndices = getGanttTargetRowIndices(rows);
                const rootIndices = [];
                targetIndices.forEach(function (rowIdx) {
                    const alreadyCovered = rootIndices.some(rootIdx => rowIdx > rootIdx && rowIdx < getChildrenEndIdx(rows, rootIdx));
                    if (!alreadyCovered) rootIndices.push(rowIdx);
                });
                return rootIndices;
            }

            function moveGanttRow(direction) {
                commitPendingGanttInputHistory();
                const rows = ganttGridAsRows();
                const selectedIndices = getGanttTargetRowIndices(rows);
                if (!selectedIndices.length) return;
                const first = selectedIndices[0];
                const last = selectedIndices[selectedIndices.length - 1];
                if (direction < 0 ? first <= 0 : last >= rows.length - 1) return;
                putGanttRowsAfter(direction < 0 ? first - 2 : last + 1, rows, selectedIndices, ganttCursor.row);
            }

            // Takes the picked rows out and puts them after the row `target` -- -1 for the top -- which
            // is not one of them. They stay picked, and the cursor stays on its row.
            function putGanttRowsAfter(target, rows, selectedIndices, cursorRow) {
                const beforeSnapshot = makeGanttSnapshot();
                const selectedSet = new Set(selectedIndices);
                const moved = rows.filter((_, i) => !selectedSet.has(i));
                const insertIdx = target + 1 - selectedIndices.filter(i => i < target).length;
                const nextCursorRow = insertIdx + Math.max(0, selectedIndices.indexOf(cursorRow));
                moved.splice(insertIdx, 0, ...selectedIndices.map(i => rows[i]));
                ganttSelectedRows = new Set(selectedIndices.map((_, i) => insertIdx + i));
                ganttLastClickedRow = nextCursorRow;
                ganttCursor = { row: nextCursorRow, col: ganttCursor.col };
                renderGanttGrid(moved);
                focusGanttCell(ganttCursor.row, ganttCursor.col, true);
                if (pushGanttHistoryIfRowsChanged(beforeSnapshot, moved)) {
                    scheduleGanttAutoApply();
                }
            }

            function deleteGanttTargetRows(col, withFocus) {
                const rows = ganttGridAsRows();
                if (!rows.length) return;
                if (rows.length <= 1) return;
                const targetIndices = getGanttTargetRowIndices(rows);
                if (!targetIndices.length) return;
                const targetSet = new Set(targetIndices);
                const remaining = rows.filter((_, i) => !targetSet.has(i));
                const nextRows = remaining.length ? remaining : [{ depth: 0, name: '', startOrRef: '', est: '', progress: '' }];
                const nextRow = Math.max(0, Math.min(targetIndices[0], nextRows.length - 1));
                rerenderGanttWithSelection(nextRows, [nextRow], nextRow, col, withFocus);
            }

            function indentGanttTargetRows(col, withFocus) {
                const rows = ganttGridAsRows();
                const targetIndices = getGanttTargetRowIndices(rows);
                const rootIndices = getGanttTargetRootIndices(rows);
                rootIndices.forEach(rowIdx => indentGanttRow(rowIdx, rows));
                rerenderGanttWithSelection(rows, targetIndices, ganttCursor.row, col, withFocus);
            }

            function outdentGanttTargetRows(col, withFocus) {
                const rows = ganttGridAsRows();
                const targetIndices = getGanttTargetRowIndices(rows);
                const rootIndices = getGanttTargetRootIndices(rows);
                rootIndices.forEach(rowIdx => outdentGanttRow(rowIdx, rows));
                rerenderGanttWithSelection(rows, targetIndices, ganttCursor.row, col, withFocus);
            }

            function getGanttRowFromMouseY(clientY) {
                let result = -1;
                $ganttInlineEditorGrid.find('tr').each(function () {
                    const rect = this.getBoundingClientRect();
                    if (clientY >= rect.top && clientY < rect.bottom) {
                        result = parseInt($(this).attr('data-r'), 10);
                        return false;
                    }
                });
                return result;
            }

            function getChildrenEndIdx(rows, rowIdx) {
                const depth = rows[rowIdx].depth;
                let end = rowIdx + 1;
                while (end < rows.length && rows[end].depth > depth) end++;
                return end;
            }

            function indentGanttRow(rowIdx, rows) {
                const prevDepth = rowIdx > 0 ? rows[rowIdx - 1].depth : -1;
                if (rows[rowIdx].depth >= prevDepth + 1) return;
                const childEnd = getChildrenEndIdx(rows, rowIdx);
                for (let i = rowIdx; i < childEnd; i++) rows[i].depth += 1;
            }

            function outdentGanttRow(rowIdx, rows) {
                if (rows[rowIdx].depth <= 0) return;
                const childEnd = getChildrenEndIdx(rows, rowIdx);
                for (let i = rowIdx; i < childEnd; i++) rows[i].depth = Math.max(0, rows[i].depth - 1);
            }

            function applyGanttBlockEditor() {
                const src = readSource();
                const block = detectGanttBlock(src);
                if (!block) return;
                const lines = src.split('\n');
                const dataLines = ganttGridAsRows().map(serializeGanttRow);
                const before = lines.slice(0, block.dataStartLineIndex);
                const after = lines.slice(block.dataEndExclusiveLineIndex);
                writeSource(before.concat(dataLines, after).join('\n'));
            }

            function scheduleGanttAutoApply() {
                if (ganttAutoApplyTimer) { clearTimeout(ganttAutoApplyTimer); ganttAutoApplyTimer = null; }
                ganttAutoApplyTimer = setTimeout(applyGanttBlockEditor, 120);
            }

            function openInlineGanttEditor() {
                const src = readSource();
                if (!detectGanttBlock(src)) return false;
                resetGanttHistory();
                ganttCursor = { row: 0, col: 0 };
                ganttSelectedRows = new Set();
                ganttLastClickedRow = -1;
                clearGanttDragState();
                renderGanttGrid(parseGanttSource(src));
                $ganttInlineEditor.addClass('visible');
                hideStandardEditor();
                $('.toolbarTableOnly').hide();
                showGridSwitch();
                $('.editHelp').hide();
                focusAndSelectGanttRow(0, 0, true);
                return true;
            }

            function closeInlineGanttEditor() {
                if (ganttAutoApplyTimer) { clearTimeout(ganttAutoApplyTimer); ganttAutoApplyTimer = null; }
                applyGanttBlockEditor();
                syncEditorToTextarea();
                resetGanttHistory();
                $ganttInlineEditor.removeClass('visible');
                showStandardEditor();
                $('.toolbarTableOnly').show();
                $('.editHelp').show();
                showGridSwitch();
            }

            function applyTableBlockEditor() {
                const src = readSource();
                const table = detectTableBlock(src);
                if (!table) {
                    alert(editText('partialNotTable'));
                    return;
                }
                const option = ($tableInlineOption.val() || table.option || 'tsv').toString().trim();
                const delimiter = option.toLowerCase().startsWith('csv') ? ',' : '\t';
                const lines = src.split('\n');
                const rows = [];
                $tableInlineEditorGrid.find('tr').each(function () {
                    const cols = [];
                    $(this).find('input').each(function () { cols.push($(this).val()); });
                    rows.push(cols.join(delimiter));
                });
                const before = lines.slice(0, table.dataStartLineIndex);
                if (table.dataStartLineIndex > 0) {
                    before[table.dataStartLineIndex - 1] = before[table.dataStartLineIndex - 1].replace(/(#!table)\b.*/i, '$1 ' + option);
                }
                const after = lines.slice(table.dataEndExclusiveLineIndex);
                writeSource(before.concat(rows, after).join('\n'));
            }
            function scheduleInlineAutoApply() {
                if (tableInlineAutoApplyTimer) {
                    clearTimeout(tableInlineAutoApplyTimer);
                    tableInlineAutoApplyTimer = null;
                }
                tableInlineAutoApplyTimer = setTimeout(function () { applyTableBlockEditor(); }, 120);
            }
            $gridSwitch.on('click', function () {
                if (!closeGrid())
                    openGrid();
                return false;
            });
            // What is written may become a block a grid opens, or stop being one.
            $textarea.on('input change', showGridSwitch);
            function tryApplyRefSubstitution($input) {
                const val = ($input.val() || '').trim();
                const match = val.match(/^#(\d+)$/);
                if (!match) return false;
                const refRowIdx = parseInt(match[1], 10) - 1;
                const refName = ($ganttInlineEditorGrid.find(`input[data-r="${refRowIdx}"][data-c="${GANTT_COL_NAME}"]`).val() || '').replace(/#\w+$/, '').trim();
                if (!refName) return false;
                $input.val(refName);
                return true;
            }

            function applyGanttRefSubstitutionWithHistory($input) {
                commitPendingGanttInputHistory();
                const beforeSnapshot = makeGanttSnapshot();
                if (!tryApplyRefSubstitution($input)) return false;
                if (pushGanttHistoryIfRowsChanged(beforeSnapshot, ganttGridAsRows())) {
                    scheduleGanttAutoApply();
                }
                return true;
            }

            $ganttInlineEditor.on('keydown', function (e) {
                handleGanttHistoryShortcut(e);
            });
            $(document).on('keydown.ganttHistory', function (e) {
                if (!$ganttInlineEditor.hasClass('visible')) return;
                if ($(e.target).closest('#ganttInlineEditor').length) return;
                const target = e.target;
                const tagName = target && target.tagName ? target.tagName.toLowerCase() : '';
                if (tagName === 'input' || tagName === 'textarea' || (target && target.isContentEditable)) return;
                handleGanttHistoryShortcut(e);
            });
            $ganttInlineEditor.on('beforeinput', 'input', function () {
                if (!ganttRestoringHistory && !ganttInputSnapshot) ganttInputSnapshot = makeGanttSnapshot();
            });
            $ganttInlineEditor.on('input', 'input', function () {
                if (ganttRestoringHistory) return;
                if (!ganttInputSnapshot) ganttInputSnapshot = makeGanttSnapshot();
                ganttRedoStack = [];
                scheduleGanttInputHistoryCommit();
                scheduleGanttAutoApply();
                updateGanttHistoryButtons();
            });
            $ganttInlineEditor.on('blur', 'input', function () {
                if (ganttRestoringHistory) return;
                commitPendingGanttInputHistory();
                if ($(this).hasClass('ganttStartOrRefInput')) {
                    applyGanttRefSubstitutionWithHistory($(this));
                }
            });
            $ganttInlineEditorGrid.on('mousedown', 'input', function (e) {
                if (e.button !== 0) return;
                const row = parseInt($(this).attr('data-r'), 10) || 0;
                const col = parseInt($(this).attr('data-c'), 10) || 0;
                beginGanttRowPointerAction(row, col, e, false);
            });
            $ganttInlineEditorGrid.on('mousedown', '.ganttRowNum', function (e) {
                if (e.button !== 0) return;
                const row = parseInt($(this).attr('data-r'), 10);
                e.preventDefault();
                beginGanttRowPointerAction(row, ganttCursor.col, e, true);
            });
            $(document).on('mousemove.ganttDrag', function (e) {
                if (!ganttDragState || !$ganttInlineEditor.hasClass('visible')) return;
                e.preventDefault();
                const targetRow = getGanttRowFromMouseY(e.clientY);
                if (targetRow < 0 || targetRow === ganttDragState.currentRow) return;
                ganttDragState.currentRow = targetRow;
                ganttDragState.moved = true;
                updateGanttDragCursorState();
                if (ganttDragState.mode === 'select') {
                    const start = Math.min(ganttDragState.startRow, targetRow);
                    const end = Math.max(ganttDragState.startRow, targetRow);
                    ganttSelectedRows = new Set();
                    for (let i = start; i <= end; i++) ganttSelectedRows.add(i);
                    ganttLastClickedRow = ganttDragState.startRow;
                    updateGanttRowSelection();
                } else if (ganttDragState.mode === 'move') {
                    $ganttInlineEditorGrid.find('tr').removeClass('ganttRowDragOver');
                    $ganttInlineEditorGrid.find(`tr[data-r="${targetRow}"]`).addClass('ganttRowDragOver');
                }
            });
            $(document).on('mouseup.ganttDrag', function () {
                if (!ganttDragState) return;
                const state = ganttDragState;
                clearGanttDragState();
                $ganttInlineEditorGrid.find('tr').removeClass('ganttRowDragOver');
                if (state.mode === 'move' && state.moved) {
                    commitPendingGanttInputHistory();
                    const selectedIndices = Array.from(ganttSelectedRows).sort((a, b) => a - b);
                    if (selectedIndices.includes(state.currentRow)) {
                        focusGanttCell(state.startRow, ganttCursor.col, true);
                        return;
                    }
                    putGanttRowsAfter(state.currentRow, ganttGridAsRows(), selectedIndices, state.startRow);
                } else if (state.mode === 'select' && state.moved) {
                    focusGanttCell(state.currentRow, ganttCursor.col, true);
                }
            });
            $ganttInlineEditor.on('focus', 'input', function () {
                ganttCursor = {
                    row: parseInt($(this).attr('data-r'), 10) || 0,
                    col: parseInt($(this).attr('data-c'), 10) || 0
                };
                focusGanttCell(ganttCursor.row, ganttCursor.col, false);
                if (!ganttRestoringHistory) ganttInputSnapshot = makeGanttSnapshot();
            });
            $ganttInlineEditor.on('keydown', 'input', function (e) {
                if (handleGanttHistoryShortcut(e)) return;
                const row = parseInt($(this).attr('data-r'), 10) || 0;
                const col = parseInt($(this).attr('data-c'), 10) || 0;
                if (e.key === 'Tab') {
                    e.preventDefault();
                    if (e.shiftKey) { outdentGanttTargetRows(col, true); } else { indentGanttTargetRows(col, true); }
                } else if (e.key === 'Enter') {
                    e.preventDefault();
                    if (col === GANTT_COL_START) applyGanttRefSubstitutionWithHistory($(this));
                    const rows = ganttGridAsRows();
                    const currentDepth = rows[row] ? rows[row].depth : 0;
                    rows.splice(row + 1, 0, { depth: currentDepth, name: '', startOrRef: '', est: '', progress: '' });
                    rerenderGanttWithCursor(rows, row + 1, col, true);
                } else if (e.key === 'Delete' && e.shiftKey) {
                    e.preventDefault();
                    deleteGanttTargetRows(col, true);
                } else if (e.key === 'ArrowUp' && e.altKey) { e.preventDefault(); moveGanttRow(-1); }
                else if (e.key === 'ArrowDown' && e.altKey) { e.preventDefault(); moveGanttRow(1); }
                else if (e.key === 'ArrowUp' && e.shiftKey) { e.preventDefault(); focusAndSelectGanttRange(row - 1, col, true); }
                else if (e.key === 'ArrowDown' && e.shiftKey) { e.preventDefault(); focusAndSelectGanttRange(row + 1, col, true); }
                else if (e.key === 'ArrowUp') { e.preventDefault(); focusAndSelectGanttRow(row - 1, col, true); }
                else if (e.key === 'ArrowDown') { e.preventDefault(); focusAndSelectGanttRow(row + 1, col, true); }
                else if (e.key === 'ArrowLeft' && (this.type === 'number' || (this.selectionStart === 0 && this.selectionEnd === 0))) { e.preventDefault(); focusGanttCell(row, col - 1, true); }
                else if (e.key === 'ArrowRight' && (this.type === 'number' || (this.selectionStart === this.value.length && this.selectionEnd === this.value.length))) { e.preventDefault(); focusGanttCell(row, col + 1, true); }
            });
            $('#ganttAddRow').on('click', function () {
                const rows = ganttGridAsRows();
                const currentDepth = rows[ganttCursor.row] ? rows[ganttCursor.row].depth : 0;
                rows.splice(ganttCursor.row + 1, 0, { depth: currentDepth, name: '', startOrRef: '', est: '', progress: '' });
                rerenderGanttWithCursor(rows, ganttCursor.row + 1, ganttCursor.col, true);
                return false;
            });
            $('#ganttDeleteRow').on('click', function () {
                deleteGanttTargetRows(ganttCursor.col, true);
                return false;
            });
            $('#ganttIndent').on('click', function () {
                indentGanttTargetRows(ganttCursor.col, true);
                return false;
            });
            $('#ganttOutdent').on('click', function () {
                outdentGanttTargetRows(ganttCursor.col, true);
                return false;
            });
            $('#ganttMoveUp').on('click', function () {
                moveGanttRow(-1);
                return false;
            });
            $('#ganttMoveDown').on('click', function () {
                moveGanttRow(1);
                return false;
            });
            $('#ganttTodayDate').on('click', function () {
                const today = new Date();
                const dateStr = `${today.getFullYear()}-${String(today.getMonth() + 1).padStart(2, '0')}-${String(today.getDate()).padStart(2, '0')}`;
                const $startInput = $ganttInlineEditorGrid.find(`input[data-r="${ganttCursor.row}"][data-c="${GANTT_COL_START}"]`);
                if ($startInput.length) {
                    commitPendingGanttInputHistory();
                    const beforeSnapshot = makeGanttSnapshot();
                    $startInput.val(dateStr);
                    if (pushGanttHistoryIfRowsChanged(beforeSnapshot, ganttGridAsRows())) {
                        scheduleGanttAutoApply();
                    }
                    focusGanttCell(ganttCursor.row, GANTT_COL_START, true);
                }
                return false;
            });
            $('#ganttUndo').on('click', function () {
                undoGanttHistory();
                return false;
            });
            $('#ganttRedo').on('click', function () {
                redoGanttHistory();
                return false;
            });
            $('#ganttToggleRaw').on('click', function () {
                closeInlineGanttEditor();
                return false;
            });
            $tableInlineEditor.on('input', 'input', scheduleInlineAutoApply);
            $tableInlineEditor.on('focus', 'input', function () {
                tableInlineCursor = {
                    row: parseInt($(this).attr('data-r'), 10) || 0,
                    col: parseInt($(this).attr('data-c'), 10) || 0
                };
                focusTableCell(tableInlineCursor.row, tableInlineCursor.col, false);
            });
            $tableInlineEditor.on('keydown', 'input', function (e) {
                const row = parseInt($(this).attr('data-r'), 10) || 0;
                const col = parseInt($(this).attr('data-c'), 10) || 0;
                if (e.key === 'Enter') {
                    e.preventDefault();
                    const size = getGridSize();
                    if (row >= size.rowCount - 1) {
                        const rows = gridAsMatrix();
                        const newRow = Array.from({ length: size.colCount }, () => '');
                        rows.push(newRow);
                        rerenderWithCursor(rows, row + 1, col, true);
                    } else {
                        focusTableCell(row + 1, col, true);
                    }
                }
                else if (e.key === 'ArrowUp') { e.preventDefault(); focusTableCell(row - 1, col, true); }
                else if (e.key === 'ArrowDown') { e.preventDefault(); focusTableCell(row + 1, col, true); }
                else if (e.key === 'ArrowLeft' && this.selectionStart === 0 && this.selectionEnd === 0) { e.preventDefault(); focusTableCell(row, col - 1, true); }
                else if (e.key === 'ArrowRight' && this.selectionStart === this.value.length && this.selectionEnd === this.value.length) { e.preventDefault(); focusTableCell(row, col + 1, true); }
            });
            $('#tableAddRow').on('click', function () {
                const size = getGridSize();
                const rows = gridAsMatrix();
                const newRow = Array.from({ length: size.colCount }, () => '');
                rows.splice(tableInlineCursor.row + 1, 0, newRow);
                rerenderWithCursor(rows, tableInlineCursor.row + 1, tableInlineCursor.col, true);
                return false;
            });
            $('#tableDeleteRow').on('click', function () {
                const rows = gridAsMatrix();
                if (rows.length <= 1) return false;
                rows.splice(tableInlineCursor.row, 1);
                rerenderWithCursor(rows, Math.max(0, tableInlineCursor.row - 1), tableInlineCursor.col, true);
                return false;
            });
            $('#tableAddCol').on('click', function () {
                const rows = gridAsMatrix();
                rows.forEach(r => r.splice(tableInlineCursor.col + 1, 0, ''));
                rerenderWithCursor(rows, tableInlineCursor.row, tableInlineCursor.col + 1, true);
                return false;
            });
            $('#tableDeleteCol').on('click', function () {
                const rows = gridAsMatrix();
                const colCount = rows[0] ? rows[0].length : 1;
                if (colCount <= 1) return false;
                rows.forEach(r => r.splice(tableInlineCursor.col, 1));
                rerenderWithCursor(rows, tableInlineCursor.row, Math.max(0, tableInlineCursor.col - 1), true);
                return false;
            });
            let globalDragCounter = 0;
            let serverAttachments = [];
            const uploadingMap = new Map();
            let macroNames = [];
            let interpreterNames = [];
            let schemaClassNames = [];
            const schemaPropertyNamesByClass = new Map();
            const schemaPropertyLoadingByClass = new Set();
            const schemaPropertyValuesByProperty = new Map();
            const schemaPropertyValuesLoading = new Set();
            let pageNames = [];
            let macroSuggestions = [];
            let activeMacroSuggestionIndex = 0;
            let macroAutocompleteContext = null;
            let autocompleteSuggestionType = null;

            function getMacroPrefix(value, cursorIndex) {
                const left = value.slice(0, cursorIndex);
                const match = left.match(/\[\[([A-Za-z0-9_]*)$/);
                if (!match)
                    return null;
                return {
                    start: cursorIndex - match[1].length,
                    prefix: match[1]
                };
            }

            function getPagePrefix(value, cursorIndex) {
                const left = value.slice(0, cursorIndex);
                const quotedMatch = left.match(/(^|[^\[])\["([^"\n]*)$/);
                if (quotedMatch)
                    return {
                        start: cursorIndex - quotedMatch[2].length,
                        prefix: quotedMatch[2]
                    };

                const match = left.match(/(^|[^\[])\[([^\[\]\n]*)$/);
                if (!match)
                    return null;
                return {
                    start: cursorIndex - match[2].length,
                    prefix: match[2]
                };
            }

            function getInterpreterPrefix(value, cursorIndex) {
                const left = value.slice(0, cursorIndex);
                const match = left.match(/\[\[\[#!([A-Za-z0-9_]*)$/);
                if (!match)
                    return null;
                return {
                    start: cursorIndex - match[1].length,
                    prefix: match[1]
                };
            }

            // What fits depends on which word of the shebang is being typed: edit.tableOptions.js.
            function getTableOptionPrefix(value, cursorIndex) {
                return window.AhaWiki.TableOptions.suggest(value.slice(0, cursorIndex));
            }

            function getSchemaBlockStart(left) {
                const openIndex = left.lastIndexOf('[[[#!');
                if (openIndex < 0)
                    return null;
                const closeIndex = left.lastIndexOf(']]]');
                if (closeIndex > openIndex)
                    return null;
                return openIndex;
            }

            function getSchemaClassPrefix(value, cursorIndex) {
                const left = value.slice(0, cursorIndex);
                const schemaBlockStart = getSchemaBlockStart(left);
                if (schemaBlockStart == null)
                    return null;
                const shebangLineStart = schemaBlockStart;
                const lineStart = left.lastIndexOf('\n') + 1;
                if (lineStart !== shebangLineStart)
                    return null;
                const shebangText = left.slice(shebangLineStart);
                // A block may name several classes. The first is offered at once, and one after it
                // when a letter of it is typed: an Enter after a space at the line's end is to end
                // the line, and would take the first offer.
                const match = shebangText.match(/^\[\[\[#!\s*Schema()(?:\s+([A-Za-z0-9_]*))?$/i)
                    || shebangText.match(/^\[\[\[#!\s*Schema((?:\s+\S+)+)\s+([A-Za-z0-9_]+)$/i);
                if (!match)
                    return null;
                const prefix = match[2] || '';
                return {
                    start: cursorIndex - prefix.length,
                    prefix: prefix,
                    named: schemaClassesIn(match[1])
                };
            }

            function schemaClassesIn(text) {
                return text.split(/\s+/).filter(Boolean);
            }

            // The line of a #!Schema block's body the cursor is on: the block's classes, as one text
            // with a space between them, and the line up to the cursor. Null on the shebang line,
            // outside a Schema block, or on a comment.
            function getSchemaBodyLine(value, cursorIndex) {
                const left = value.slice(0, cursorIndex);
                const schemaBlockStart = getSchemaBlockStart(left);
                if (schemaBlockStart == null)
                    return null;

                const shebangLineEnd = value.indexOf('\n', schemaBlockStart);
                if (shebangLineEnd < 0 || cursorIndex <= shebangLineEnd)
                    return null;
                const schemaShebangLine = value.slice(schemaBlockStart, shebangLineEnd);
                // Until 2026-12-26 this took one class and nothing after it, so a block of two
                // classes, or with a space at the line's end, was offered no property and no value.
                const schemaClassMatch = schemaShebangLine.match(/^\[\[\[#!\s*Schema((?:\s+\S+)*)\s*$/i);
                if (!schemaClassMatch)
                    return null;

                const lineLeft = left.slice(left.lastIndexOf('\n') + 1);
                if (/^\s*#/.test(lineLeft))
                    return null;
                return { schemaClass: schemaClassesIn(schemaClassMatch[1]).join(' '), lineLeft: lineLeft };
            }

            function getSchemaPropertyPrefix(value, cursorIndex) {
                const line = getSchemaBodyLine(value, cursorIndex);
                if (!line)
                    return null;
                const lineLeft = line.lineLeft;
                if (lineLeft.includes('\t') || /\s{2,}/.test(lineLeft))
                    return null;
                const match = lineLeft.match(/^\s*([A-Za-z0-9_]*)$/);
                if (!match)
                    return null;

                const prefix = match[1] || '';
                return {
                    start: cursorIndex - prefix.length,
                    prefix: prefix,
                    schemaClass: line.schemaClass
                };
            }

            // A value after a property's tab -- the last cell, when a line holds several -- with a
            // letter or more typed: the values that property already has here are offered
            // (/api/schemaPropertyValues, since 2026-12-21). Not on an empty cell, where an Enter
            // that ends a line without a value would take the first offer instead.
            function getSchemaValuePrefix(value, cursorIndex) {
                const line = getSchemaBodyLine(value, cursorIndex);
                if (!line)
                    return null;
                const match = line.lineLeft.match(/^\s*([A-Za-z0-9_]+)\t(?:[^\t]*\t)*([^\t\[]+)$/);
                if (!match)
                    return null;
                return {
                    start: cursorIndex - match[2].length,
                    prefix: match[2],
                    property: match[1]
                };
            }

            function ensureSchemaPropertyValues(property) {
                if (!AhaWikiEditConfig.api.schemaPropertyValues || schemaPropertyValuesByProperty.has(property) || schemaPropertyValuesLoading.has(property))
                    return;
                schemaPropertyValuesLoading.add(property);
                $.get(AhaWikiEditConfig.api.schemaPropertyValues, { property: property })
                    .done(function (data) {
                        schemaPropertyValuesByProperty.set(property, Array.isArray(data) ? data : []);
                        const cm = getEditor();
                        if (cm) {
                            updateMacroAutocompleteForCodeMirror(cm);
                        } else {
                            updateMacroAutocompleteForTextarea();
                        }
                    })
                    .fail(function () {
                        schemaPropertyValuesByProperty.set(property, []);
                    })
                    .always(function () {
                        schemaPropertyValuesLoading.delete(property);
                    });
            }

            function schemaPropertyCacheKey(schemaClass) {
                return schemaClass || '__ALL__';
            }

            function ensureSchemaPropertyNames(schemaClass) {
                const cacheKey = schemaPropertyCacheKey(schemaClass);
                if (schemaPropertyNamesByClass.has(cacheKey) || schemaPropertyLoadingByClass.has(cacheKey))
                    return;

                schemaPropertyLoadingByClass.add(cacheKey);
                const query = schemaClass
                    ? { schemaClass: schemaClass, source: 'class-or-recommended' }
                    : {};
                $.get(AhaWikiEditConfig.api.schemaPropertyNames, query)
                    .done(function (data) {
                        const names = Array.isArray(data) ? data : [];
                        schemaPropertyNamesByClass.set(cacheKey, names);
                        const cm = getEditor();
                        if (cm) {
                            updateMacroAutocompleteForCodeMirror(cm);
                        } else {
                            updateMacroAutocompleteForTextarea();
                        }
                    })
                    .fail(function () {
                        schemaPropertyNamesByClass.set(cacheKey, []);
                    })
                    .always(function () {
                        schemaPropertyLoadingByClass.delete(cacheKey);
                    });
            }

            function hideMacroAutocomplete() {
                $macroAutocomplete.hide().empty();
                macroSuggestions = [];
                activeMacroSuggestionIndex = 0;
                macroAutocompleteContext = null;
                autocompleteSuggestionType = null;
            }

            // 자동완성이 떠 있는 동안 이 키들은 자동완성의 것이고, 편집기는 손대면 안 된다.
            // AhaWiki.Editor 에 이 함수를 넘겨 두면 두 핸들러의 등록 순서와 무관하게 답이 같다.
            //
            // 자동완성이 키를 사양하는 경우(이미 정확히 다 친 경우)에는 먼저 팝업을 닫으므로,
            // 그 뒤 편집기가 물어보면 false 가 되어 원래대로 들여쓰기·리스트 이어쓰기가 된다.
            const autocompleteOwnedKeys = ['Tab', 'Enter', 'ArrowUp', 'ArrowDown', 'Escape'];
            function autocompleteOwnsKey(e) {
                return !!e && autocompleteOwnedKeys.indexOf(e.key) !== -1 && $macroAutocomplete.is(':visible');
            }

            // What those keys do to the list, in either of the two editors.
            function takeAutocompleteKey(e) {
                if (!autocompleteOwnsKey(e))
                    return;
                if (e.key === 'ArrowDown' || e.key === 'ArrowUp') {
                    e.preventDefault();
                    moveMacroSuggestion(e.key === 'ArrowDown' ? 1 : -1);
                } else if (e.key === 'Escape') {
                    e.preventDefault();
                    hideMacroAutocomplete();
                } else if (shouldSkipAutocompleteApply(readSource(), activeMacroSuggestionIndex)) {
                    hideMacroAutocomplete();
                } else {
                    e.preventDefault();
                    applyMacroAutocompleteSuggestion(activeMacroSuggestionIndex);
                }
            }

            function renderMacroAutocomplete() {
                $macroAutocomplete.empty();
                macroSuggestions.forEach(function (name, index) {
                    const $item = $('<div class="macroAutocompleteItem"></div>')
                        .text(name)
                        .toggleClass('active', index === activeMacroSuggestionIndex)
                        .on('mousedown', function (e) {
                            e.preventDefault();
                            applyMacroAutocompleteSuggestion(index);
                        });
                    $macroAutocomplete.append($item);
                });
                const $activeItem = $macroAutocomplete.find('.macroAutocompleteItem.active').first();
                if ($activeItem.length) {
                    $activeItem.get(0).scrollIntoView({ block: 'nearest' });
                }
            }

            function applyMacroAutocompleteSuggestion(index) {
                if (!macroAutocompleteContext || !macroSuggestions.length)
                    return;
                const selected = macroSuggestions[index];
                if (!selected)
                    return;

                const selectionStart = macroAutocompleteContext.start;
                const selectionEnd = macroAutocompleteContext.cursor;

                // 좌표는 목록이 떠오를 때 재둔 것이라, 그 사이 누가 문서를 건드렸으면 이미 다른
                // 곳을 가리킨다. 그 자리에 그때 그 글자가 아직 있는지 확인하고, 아니면 아무것도
                // 하지 않는다. 잘못된 자리를 덮어쓰는 것보다 완성이 한 번 불발되는 편이 낫다.
                const liveEditor = macroAutocompleteContext.type === 'codemirror' ? getEditor() : $textarea.get(0);
                const liveValue = liveEditor
                    ? (macroAutocompleteContext.type === 'codemirror' ? liveEditor.getValue() : liveEditor.value)
                    : null;
                if (liveValue === null || liveValue.slice(selectionStart, selectionEnd) !== macroAutocompleteContext.prefix) {
                    hideMacroAutocomplete();
                    return;
                }

                const isMacroAutocomplete = autocompleteSuggestionType === 'macro';
                const insertText = isMacroAutocomplete ? (selected + '()') : selected;
                const cursorOffset = isMacroAutocomplete ? (selected.length + 1) : selected.length;
                if (macroAutocompleteContext.type === 'codemirror') {
                    const cm = getEditor();
                    if (!cm) {
                        hideMacroAutocomplete();
                        return;
                    }
                    const from = cm.posFromIndex(selectionStart);
                    const to = cm.posFromIndex(selectionEnd);
                    cm.replaceRange(insertText, from, to);
                    const cursor = cm.posFromIndex(selectionStart + cursorOffset);
                    cm.setCursor(cursor);
                    cm.focus();
                    cm.save();
                    $textarea.trigger('input');
                } else {
                    const element = $textarea.get(0);
                    if (!element) {
                        hideMacroAutocomplete();
                        return;
                    }
                    const value = element.value;
                    element.value = value.substring(0, selectionStart) + insertText + value.substring(selectionEnd);
                    element.selectionStart = selectionStart + cursorOffset;
                    element.selectionEnd = selectionStart + cursorOffset;
                    $(element).focus().trigger('input');
                }

                hideMacroAutocomplete();
            }

            function moveMacroSuggestion(delta) {
                if (!macroSuggestions.length)
                    return;
                const len = macroSuggestions.length;
                activeMacroSuggestionIndex = (activeMacroSuggestionIndex + delta + len) % len;
                renderMacroAutocomplete();
            }

            function hasExactAutocompleteMatch(prefix, list) {
                if (!prefix)
                    return false;
                const prefixLower = prefix.toLowerCase();
                return list.some(function (name) {
                    return name.toLowerCase() === prefixLower;
                });
            }

            function shouldSkipAutocompleteApply(currentValue, index) {
                if (!macroAutocompleteContext || !macroSuggestions.length)
                    return true;
                const selected = macroSuggestions[index];
                if (!selected)
                    return true;
                const currentToken = currentValue.slice(macroAutocompleteContext.start, macroAutocompleteContext.cursor);
                return currentToken.toLowerCase() === selected.toLowerCase();
            }

            function showMacroAutocomplete(context) {
                const pagePrefixInfo = getPagePrefix(context.value, context.cursor);
                const macroPrefixInfo = getMacroPrefix(context.value, context.cursor);
                const interpreterPrefixInfo = getInterpreterPrefix(context.value, context.cursor);
                const tableOptionPrefixInfo = getTableOptionPrefix(context.value, context.cursor);
                const schemaClassPrefixInfo = getSchemaClassPrefix(context.value, context.cursor);
                const schemaPropertyPrefixInfo = getSchemaPropertyPrefix(context.value, context.cursor);
                const schemaValuePrefixInfo = getSchemaValuePrefix(context.value, context.cursor);
                const autocompleteType = interpreterPrefixInfo
                    ? 'interpreter'
                    : tableOptionPrefixInfo
                        ? 'table-option'
                    : schemaClassPrefixInfo
                        ? 'schema-class'
                    : schemaPropertyPrefixInfo
                        ? 'schema-property'
                    : macroPrefixInfo
                        ? 'macro'
                        : pagePrefixInfo
                            ? 'page'
                        : schemaValuePrefixInfo
                            ? 'schema-value'
                            : null;
                const prefixInfo = interpreterPrefixInfo || tableOptionPrefixInfo || schemaClassPrefixInfo || schemaPropertyPrefixInfo || macroPrefixInfo || pagePrefixInfo || schemaValuePrefixInfo;
                if (autocompleteType === 'schema-property')
                    ensureSchemaPropertyNames((prefixInfo && prefixInfo.schemaClass) || '');
                if (autocompleteType === 'schema-value')
                    ensureSchemaPropertyValues(prefixInfo.property);
                const sourceNames = autocompleteType === 'interpreter'
                    ? interpreterNames
                    : autocompleteType === 'table-option'
                        ? tableOptionPrefixInfo.names
                    : autocompleteType === 'schema-class'
                        ? schemaClassNames.filter(name => !schemaClassPrefixInfo.named.includes(name))
                    : autocompleteType === 'schema-property'
                        ? (schemaPropertyNamesByClass.get(schemaPropertyCacheKey((prefixInfo && prefixInfo.schemaClass) || '')) || [])
                    : autocompleteType === 'macro'
                        ? macroNames
                        : autocompleteType === 'page'
                            ? pageNames
                        : autocompleteType === 'schema-value'
                            ? (schemaPropertyValuesByProperty.get(prefixInfo.property) || [])
                            : [];

                if (!prefixInfo || !sourceNames.length) {
                    hideMacroAutocomplete();
                    return;
                }

                const prefixLower = prefixInfo.prefix.toLowerCase();
                const list = sourceNames.filter(function (name) {
                    return !prefixLower || name.toLowerCase().indexOf(prefixLower) === 0;
                }).slice(0, 30);

                if (!list.length) {
                    hideMacroAutocomplete();
                    return;
                }

                if (hasExactAutocompleteMatch(prefixInfo.prefix, list)) {
                    hideMacroAutocomplete();
                    return;
                }

                macroSuggestions = list;
                activeMacroSuggestionIndex = 0;
                macroAutocompleteContext = {
                    type: context.type,
                    start: prefixInfo.start,
                    cursor: context.cursor,
                    // 무엇을 완성하려던 것인지. 적용 시점에 문서가 그대로인지 확인하는 데 쓴다.
                    prefix: prefixInfo.prefix
                };
                autocompleteSuggestionType = autocompleteType;
                renderMacroAutocomplete();
                const left = context.rect.left + window.scrollX;
                const top = context.rect.bottom + window.scrollY + 4;
                $macroAutocomplete.css({ left: left + 'px', top: top + 'px' }).show();
            }

            function textareaCursorRect(element) {
                const rect = element.getBoundingClientRect();
                return { left: rect.left + 12, bottom: rect.top + 28 };
            }

            function updateMacroAutocompleteForTextarea() {
                if (getEditor()) {
                    hideMacroAutocomplete();
                    return;
                }
                const element = $textarea.get(0);
                if (!element)
                    return;
                showMacroAutocomplete({
                    type: 'textarea',
                    value: element.value,
                    cursor: element.selectionStart,
                    rect: textareaCursorRect(element)
                });
            }

            function updateMacroAutocompleteForCodeMirror(cm) {
                const cursor = cm.getDoc().getCursor();
                const cursorCoords = cm.cursorCoords(cursor, 'window');
                showMacroAutocomplete({
                    type: 'codemirror',
                    value: cm.getValue(),
                    cursor: cm.indexFromPos(cursor),
                    rect: { left: cursorCoords.left, bottom: cursorCoords.bottom }
                });
            }

            function loadMacroNames() {
                $.get(AhaWikiEditConfig.api.macroNames)
                    .done(function (data) {
                        macroNames = Array.isArray(data) ? data : [];
                    })
                    .fail(function () {
                        macroNames = [];
                    });
            }

            function loadInterpreterNames() {
                $.get(AhaWikiEditConfig.api.interpreterNames)
                    .done(function (data) {
                        interpreterNames = Array.isArray(data) ? data : [];
                    })
                    .fail(function () {
                        interpreterNames = [];
                    });
            }

            function loadSchemaClassNames() {
                $.get(AhaWikiEditConfig.api.schemaClassNames)
                    .done(function (data) {
                        schemaClassNames = Array.isArray(data) ? data : [];
                    })
                    .fail(function () {
                        schemaClassNames = [];
                    });
            }

            function loadSchemaPropertyNames() {
                ensureSchemaPropertyNames('');
            }

            function loadPageNames() {
                $.get(AhaWikiEditConfig.api.pageNames)
                    .done(function (data) {
                        pageNames = Array.isArray(data) ? data : [];
                    })
                    .fail(function () {
                        pageNames = [];
                    });
            }

            function getEditor() {
                return editor || window.AhaWikiCodeMirrorEditor;
            }

            function syncEditorToTextarea() {
                const cm = getEditor();
                if (cm)
                    cm.save();
            }

            function insertTextAtCursor(text) {
                const cm = getEditor();
                if (cm) {
                    cm.replaceSelection(text, 'end');
                    cm.focus();
                    cm.save();
                    $textarea.trigger('change');
                    return;
                }
                $textarea.insertAtCaret(text);
                $textarea.change();
            }

            // The formatting help (EditHelp.scala): a row puts its markup where the cursor is. A
            // block -- a list, a table -- only means anything at the start of a line, so it gets a
            // line of its own: a line break before it when the cursor is mid-line, one after it.
            function insertEditHelpMarkup(row) {
                const markup = row.getAttribute('data-markup') || '';
                if (row.getAttribute('data-block') !== 'true') {
                    insertTextAtCursor(markup);
                    return;
                }
                const cm = getEditor();
                const atLineStart = cm
                    ? cm.getCursor('from').ch === 0
                    : (function (el) { return el.selectionStart === 0 || el.value.charAt(el.selectionStart - 1) === '\n'; })($textarea.get(0));
                insertTextAtCursor((atLineStart ? '' : '\n') + markup + '\n');
            }
            $('.editHelpRow')
                .on('click', function (e) {
                    // "자세히" opens the block's page in a new tab; it is not a request to insert.
                    if ($(e.target).closest('a').length) return;
                    insertEditHelpMarkup(this);
                })
                .on('keydown', function (e) {
                    if (e.target !== this) return;
                    if (e.key !== 'Enter' && e.key !== ' ') return;
                    e.preventDefault();
                    insertEditHelpMarkup(this);
                });

            // The search box keeps the rows whose label, markup or explanation hold every word
            // typed; a group with none left loses its title too.
            function filterEditHelp(query) {
                const words = query.toLowerCase().split(/\s+/).filter(Boolean);
                let shown = 0;
                $('.editHelpGroup').each(function () {
                    let shownInGroup = 0;
                    $(this).find('.editHelpRow').each(function () {
                        const haystack = this.getAttribute('data-search') || '';
                        const match = words.every(function (word) { return haystack.indexOf(word) !== -1; });
                        this.hidden = !match;
                        if (match) shownInGroup++;
                    });
                    this.hidden = shownInGroup === 0;
                    shown += shownInGroup;
                });
                $('.editHelpEmpty').prop('hidden', shown > 0);
                setTimeout(adjustEditorLayoutHeight, 0);
            }
            $('.editHelpSearch')
                .on('input', function () { filterEditHelp(this.value); })
                .on('keydown', function (e) {
                    // Enter in the box inserts the first row left, then goes back to writing.
                    if (e.key === 'Enter') {
                        e.preventDefault();
                        const first = $('.editHelpRow').filter(function () { return !this.hidden; }).get(0);
                        if (first) insertEditHelpMarkup(first);
                    } else if (e.key === 'Escape') {
                        this.value = '';
                        filterEditHelp('');
                    }
                });

            // Light the row about what the cursor is on (AhaWiki.EditHelpContext.kindAt), and
            // bring it into view inside the help -- only when the kind changes, so moving along a
            // line does not keep scrolling the help under the reader.
            let editHelpCurrentKind = null;
            function markEditHelpRowForCursor(cm) {
                if (!window.AhaWiki || !window.AhaWiki.EditHelpContext) return;
                const cursor = cm.getCursor();
                const kind = window.AhaWiki.EditHelpContext.kindAt(function (i) { return cm.getLine(i); }, cursor.line, cursor.ch);
                if (kind === editHelpCurrentKind) return;
                editHelpCurrentKind = kind;
                const $rows = $('.editHelpRow').removeClass('editHelpCurrent');
                if (!kind) return;
                const $current = $rows.filter(function () { return this.getAttribute('data-kind') === kind; }).addClass('editHelpCurrent');
                const body = document.querySelector('.editHelp[open] .editHelpBody');
                const first = $current.get(0);
                if (body && first && !first.hidden) {
                    const row = first.getBoundingClientRect();
                    const view = body.getBoundingClientRect();
                    if (row.top < view.top || row.bottom > view.bottom)
                        body.scrollTop += row.top - view.top - 40;
                }
            }

            // Formatting toolbar. Read the selection, compute the edit with the pure ops in
            // AhaWiki.Format, and apply it -- via replaceRange on CodeMirror so its undo history
            // survives, or by splicing the textarea value on the fallback path.
            function formatSelection() {
                const cm = getEditor();
                if (cm)
                    return { value: cm.getValue(), s: cm.indexFromPos(cm.getCursor('from')), e: cm.indexFromPos(cm.getCursor('to')) };
                const el = $textarea.get(0);
                return { value: el.value, s: el.selectionStart || 0, e: el.selectionEnd || 0 };
            }

            function applyFormatEdit(edit) {
                const cm = getEditor();
                if (cm) {
                    cm.replaceRange(edit.replacement, cm.posFromIndex(edit.rangeStart), cm.posFromIndex(edit.rangeEnd));
                    cm.setSelection(cm.posFromIndex(edit.selectionStart), cm.posFromIndex(edit.selectionEnd));
                    cm.focus();
                    cm.save();
                    $textarea.trigger('change');
                    return;
                }
                const el = $textarea.get(0);
                el.value = el.value.slice(0, edit.rangeStart) + edit.replacement + el.value.slice(edit.rangeEnd);
                el.selectionStart = edit.selectionStart;
                el.selectionEnd = edit.selectionEnd;
                el.focus();
                $textarea.change();
            }

            const formatActions = {
                bold: sel => AhaWiki.Format.wrap(sel.value, sel.s, sel.e, "'''", "'''"),
                italic: sel => AhaWiki.Format.wrap(sel.value, sel.s, sel.e, "''", "''"),
                underline: sel => AhaWiki.Format.wrap(sel.value, sel.s, sel.e, '__', '__'),
                strike: sel => AhaWiki.Format.wrap(sel.value, sel.s, sel.e, '~~', '~~'),
                code: sel => AhaWiki.Format.wrap(sel.value, sel.s, sel.e, '`', '`'),
                link: sel => AhaWiki.Format.wrap(sel.value, sel.s, sel.e, '[', ']'),
                heading: sel => AhaWiki.Format.prefixLines(sel.value, sel.s, sel.e, '== '),
                ul: sel => AhaWiki.Format.prefixLines(sel.value, sel.s, sel.e, ' * '),
            };

            $('.formatButton').on('click', function (e) {
                e.preventDefault();
                const action = formatActions[$(this).data('format')];
                if (action)
                    applyFormatEdit(action(formatSelection()));
            });

            function hasFiles(event) {
                const dataTransfer = event.originalEvent && event.originalEvent.dataTransfer;
                const types = dataTransfer && dataTransfer.types;
                return !!(types && Array.from(types).indexOf('Files') !== -1);
            }

            function formatFileSize(bytes) {
                if (bytes < 1024)
                    return bytes + ' B';
                if (bytes < 1024 * 1024)
                    return (bytes / 1024).toFixed(1) + ' KB';
                return (bytes / (1024 * 1024)).toFixed(1) + ' MB';
            }

            function filenameFromObjectKey(objectKey) {
                if (!objectKey)
                    return '';
                const segments = objectKey.split('/');
                return segments[segments.length - 1] || objectKey;
            }

            function renderThumbnail(attachment) {
                const contentType = attachment.contentType || '';
                const fileUrl = attachment.fileUrl || '';
                if (contentType.indexOf('image/') === 0 && fileUrl) {
                    return $('<img/>', {
                        class: 'attachmentThumb',
                        src: fileUrl,
                        alt: attachment.originalFilename || attachment.objectKey
                    });
                }
                return $('<i/>', { class: 'far fa-file' });
            }

            function renderAttachmentList() {
                $attachmentList.empty();
                if (!uploadingMap.size && (!serverAttachments || !serverAttachments.length)) {
                    return;
                }

                Array.from(uploadingMap.values()).forEach(function (uploading) {
                    const $item = $('<div/>', { class: 'attachmentItem' });
                    const $body = $('<div/>', { class: 'attachmentItemBody' });
                    const $thumbWrap = $('<div/>', { class: 'attachmentThumbWrap' }).append($('<i/>', { class: 'fas fa-upload' }));
                    const $content = $('<div/>', { class: 'attachmentContent' }).css('flex', '1');
                    const $meta = $('<div/>', { class: 'attachmentItemMeta' });
                    const $name = $('<div/>', { class: 'attachmentName' }).text(uploading.originalFilename);
                    const stateClass = uploading.failed ? 'attachmentMeta failed' : 'attachmentMeta uploading';
                    const stateText = uploading.failed ? '업로드 실패' : ('업로드중 ' + uploading.progress + '%');
                    const $subMeta = $('<div/>', { class: stateClass }).text(stateText);
                    const $track = $('<div/>', { class: 'uploadProgressTrack' });
                    const $bar = $('<div/>', { class: 'uploadProgressBar' }).css('width', (uploading.progress || 0) + '%');

                    $track.append($bar);
                    $meta.append($name);
                    $content.append($meta, $subMeta, $track);
                    $body.append($thumbWrap, $content);
                    $item.append($body);
                    $attachmentList.append($item);
                });

                serverAttachments.forEach(function (attachment) {
                    const $item = $('<div/>', { class: 'attachmentItem' });
                    const $body = $('<div/>', { class: 'attachmentItemBody' });
                    const $thumbWrap = $('<div/>', { class: 'attachmentThumbWrap' }).append(renderThumbnail(attachment));
                    const $content = $('<div/>', { class: 'attachmentContent' }).css('flex', '1');
                    const $meta = $('<div/>', { class: 'attachmentItemMeta' });
                    const displayName = filenameFromObjectKey(attachment.objectKey) || attachment.originalFilename || attachment.objectKey;
                    const $name = $('<div/>', { class: 'attachmentName' }).text(displayName);
                    const $actions = $('<div/>', { class: 'attachmentActions' });
                    const $insert = $('<button/>', { type: 'button', class: 'attachmentButton insert', title: '삽입' })
                        .html('<i class="fas fa-file-import"></i>');
                    const $delete = $('<button/>', { type: 'button', class: 'attachmentButton delete', title: '삭제' })
                        .html('<i class="fas fa-trash-alt"></i>');
                    const integrityStatus = attachment.integrityStatus || 'UNKNOWN';
                    const integrityLabel = integrityStatus === 'OK' ? '' : (integrityStatus === 'S3_ONLY' ? ' · S3_ONLY (DB 레코드 없음)' : ' · DB_ONLY (S3 확인 필요)');
                    const metaClass = integrityStatus === 'OK' ? 'attachmentMeta' : 'attachmentMeta failed';
                    const $subMeta = $('<div/>', { class: metaClass }).text((attachment.contentType || '') + ' · ' + Number(attachment.fileSize || 0).toLocaleString() + ' bytes' + integrityLabel);

                    $insert.on('click', function () {
                        if (!attachment.attachmentMacro)
                            return;
                        insertTextAtCursor(attachment.attachmentMacro + '\n');
                    });

                    $delete.on('click', function () {
                        if (!confirm(editText('attachment.deleteConfirm')))
                            return;
                        // evenIfNamed: without it the server keeps a file the saved text still
                        // names, and here a person picked the file while editing the text that
                        // will name it or not (WikiAttachment.deleteAttachment).
                        $.post('/api/deleteAttachment', {
                            csrfToken: $('[name=csrfToken]').val(),
                            pageName: AhaWikiEditConfig.pageName,
                            objectKey: attachment.objectKey,
                            evenIfNamed: true
                        }).done(function () {
                            loadAttachments();
                        }).fail(function (jqXHR) {
                            alert(editText('attachment.deleteFailed') + ' ' + (jqXHR.responseText || jqXHR.statusText));
                        });
                    });

                    if (integrityStatus !== 'S3_ONLY') {
                        $actions.append($insert, $delete);
                    }
                    $meta.append($name, $actions);
                    $content.append($meta, $subMeta);
                    $body.append($thumbWrap, $content);
                    $item.append($body);
                    $attachmentList.append($item);
                });
            }

            function loadAttachments() {
                $.get('/api/pageAttachments', { pageName: AhaWikiEditConfig.pageName })
                    .done(function (data) {
                        serverAttachments = data && data.attachments ? data.attachments : [];
                        renderAttachmentList();
                    })
                    .fail(function (jqXHR) {
                        alert(editText('attachment.listFailed') + ' ' + (jqXHR.responseText || jqXHR.statusText));
                    });
            }

            // The two upload routes share one body limit. A file larger than it is refused before
            // it is sent: otherwise the whole file goes up first and the answer is the server's 413
            // page, which the alert used to print as raw HTML. A file just under the limit can still
            // be refused, because the form around it counts too, so a 413 says the same sentence.
            function uploadTooLargeText() {
                return editText('upload.tooLarge').replace('{max}', formatFileSize(AhaWikiEditConfig.maxUploadBytes));
            }

            function refuseIfTooLarge(failedKey, file) {
                if (!AhaWikiEditConfig.maxUploadBytes || !file || file.size <= AhaWikiEditConfig.maxUploadBytes)
                    return false;
                alert(editText(failedKey) + ' ' + (file.name || '') + ' (' + formatFileSize(file.size) + ')\n' + uploadTooLargeText());
                return true;
            }

            function uploadFailedText(failedKey, jqXHR) {
                const reason = jqXHR.status === 413 ? uploadTooLargeText() : (jqXHR.responseText || jqXHR.statusText);
                return editText(failedKey) + ' ' + reason;
            }

            // The token goes in a header: the server does not look for one in an upload (Filters.scala).
            function upload(url, file, filename, options) {
                const formData = new FormData();
                formData.append('pageName', AhaWikiEditConfig.pageName);
                formData.append('file', file, filename);
                return $.ajax(Object.assign({
                    url: url,
                    method: 'POST',
                    headers: {'Csrf-Token': $('[name=csrfToken]').val()},
                    data: formData,
                    processData: false,
                    contentType: false
                }, options));
            }

            function uploadFile(file) {
                if (refuseIfTooLarge('upload.fileFailed', file))
                    return;
                const uploadId = Date.now() + '-' + Math.random().toString(36).slice(2);
                uploadingMap.set(uploadId, {
                    originalFilename: file.name,
                    progress: 0,
                    failed: false
                });
                renderAttachmentList();

                return upload('/api/uploadAttachment', file, file.name, {
                    xhr: function () {
                        const xhr = $.ajaxSettings.xhr();
                        if (xhr.upload) {
                            xhr.upload.addEventListener('progress', function (e) {
                                if (!e.lengthComputable)
                                    return;
                                const percent = Math.max(0, Math.min(100, Math.floor((e.loaded / e.total) * 100)));
                                const uploading = uploadingMap.get(uploadId);
                                if (!uploading)
                                    return;
                                uploading.progress = percent;
                                uploadingMap.set(uploadId, uploading);
                                renderAttachmentList();
                            });
                        }
                        return xhr;
                    }
                }).done(function (data) {
                    if (data && data.attachmentMacro) {
                        insertTextAtCursor(data.attachmentMacro + '\n');
                    } else {
                        alert(editText('upload.fileFailed'));
                    }
                    uploadingMap.delete(uploadId);
                    loadAttachments();
                }).fail(function (jqXHR) {
                    const uploading = uploadingMap.get(uploadId);
                    if (uploading) {
                        uploading.progress = 100;
                        uploading.failed = true;
                        uploadingMap.set(uploadId, uploading);
                        renderAttachmentList();
                    }
                    alert(uploadFailedText('upload.fileFailed', jqXHR));
                });
            }

            function uploadFiles(fileList) {
                const files = Array.from(fileList || []);
                if (!files.length)
                    return;
                files.forEach(uploadFile);
            }

            $('.openAttachmentUpload').on('click', function (e) {
                e.preventDefault();
                $uploadInput.trigger('click');
            });
            $uploadInput.on('change', function () {
                uploadFiles(this.files);
                $(this).val('');
            });
            loadAttachments();
            loadMacroNames();
            loadInterpreterNames();
            loadSchemaClassNames();
            loadSchemaPropertyNames();
            loadPageNames();

            $(document).on('dragenter', function (e) {
                if (!hasFiles(e))
                    return;
                e.preventDefault();
                globalDragCounter += 1;
                $uploadDragOverlay.addClass('visible');
            });
            $(document).on('dragover', function (e) {
                if (!hasFiles(e))
                    return;
                e.preventDefault();
            });
            $(document).on('dragleave', function (e) {
                if (!hasFiles(e))
                    return;
                e.preventDefault();
                globalDragCounter = Math.max(0, globalDragCounter - 1);
                if (globalDragCounter === 0)
                    $uploadDragOverlay.removeClass('visible');
            });
            $(document).on('drop', function (e) {
                if (!hasFiles(e))
                    return;
                e.preventDefault();
                uploadFiles(e.originalEvent.dataTransfer.files);
                globalDragCounter = 0;
                $uploadDragOverlay.removeClass('visible');
            });

            $("html").pasteImageReader(function(results) {
                if (refuseIfTooLarge('upload.imageFailed', results.file))
                    return;
                upload('/api/uploadClipboardImage', results.file, results.name || 'clipboard').done(function (data) {
                    if (data && data.attachmentMacro) {
                        insertTextAtCursor(data.attachmentMacro + '\n');
                        loadAttachments();
                    } else {
                        alert(editText('upload.imageFailed'));
                    }
                }).fail(function (jqXHR) {
                    alert(uploadFailedText('upload.imageFailed', jqXHR));
                });
            });




            var $form = $(".form");
            $form.validate({
                rules: { comment: "required" },
                errorPlacement: function () { }
            });
            // A web save needs a reCAPTCHA token whenever reCAPTCHA is on, and a token passes one
            // check and lasts two minutes. So every submit stops in beforeSerialize, asks for a new
            // token, puts it in the form and submits again; see AhaWiki.ReCaptcha.js. The old way,
            // one token fetched on load and then every 60 seconds, sent a spent token on a second
            // save within the minute and an empty one on a save made before the first fetch came back.
            const saveReCaptcha = window.AhaWiki && window.AhaWiki.ReCaptcha;
            let recaptchaTokenFilled = false;
            let recaptchaTokenPending = false;
            if (saveReCaptcha)
                saveReCaptcha.preload();
            $form.ajaxForm({
                beforeSerialize: function () {
                    if (!saveReCaptcha || !saveReCaptcha.isEnabled())
                        return true;
                    if (recaptchaTokenFilled) {
                        recaptchaTokenFilled = false;
                        return true;
                    }
                    if (recaptchaTokenPending)
                        return false;
                    recaptchaTokenPending = true;
                    saveReCaptcha.token('save').then(function (token) {
                        $form.find('input[name=recaptcha]').val(token);
                        recaptchaTokenFilled = true;
                        $form.submit();
                    }, function () {
                        alert(editText('save.noRecaptcha'));
                    }).finally(function () {
                        recaptchaTokenPending = false;
                    });
                    return false;
                },
                success: function(result) {
                    editDraft.saved();
                    location.href = location.pathname;
                },
                error: function (jqXHR) {
                    if(jqXHR.status === 403 && /^reCAPTCHA/.test(jqXHR.responseText || '')) {
                        alert(`${editText('save.notSaved')} - ${jqXHR.responseText}. ${editText('save.retryToken')}`);
                        return;
                    }
                    if(jqXHR.status === 403) {
                        alert(`${editText('save.permissionDenied')} - ${jqXHR.responseText}`);
                        return;
                    }
                    if(jqXHR.status === 409) {
                        alert(editText('save.conflict'));
                        return;
                    }
                    if(jqXHR.status === 400 && jqXHR.responseText === "body == latestText") {
                        alert(editText('save.sameContent'));
                        return;
                    }

                    alert(jqXHR.statusText);
                }
            });


            if (window.CodeMirror && window.AhaWikiCodeMirrorAhaMarkMode) {
                const modeName = window.AhaWikiCodeMirrorAhaMarkMode();
                editor = CodeMirror.fromTextArea($textarea.get(0), {
                    mode: modeName,
                    lineNumbers: true,
                    lineWrapping: false,
                    indentUnit: 4,
                    tabSize: 4
                });
                window.AhaWikiCodeMirrorEditor = editor;
                // The editor's text is in the wiki's code font -- Ubuntu Mono, and Nanum Gothic
                // Coding for Korean -- web fonts of this server (edit.less, the .monospace()
                // mixin), which come after the editor has measured its letters, and CodeMirror
                // does not measure them again by itself. Left so, it kept Consolas's widths: a
                // line-number column too wide and a sideways scroll some 10% past the longest line.
                // Measured on 2026-12-21, with the font served at once. Which faces count is read
                // off the editor's own font-family, so the list stays in the stylesheet alone.
                if (document.fonts) {
                    const unquoted = function (name) { return name.trim().replace(/^["']|["']$/g, ''); };
                    const families = getComputedStyle(editor.getWrapperElement()).fontFamily.split(',').map(unquoted);
                    document.fonts.addEventListener('loadingdone', function (e) {
                        if (e.fontfaces.some(function (face) { return families.indexOf(unquoted(face.family)) >= 0; }))
                            editor.refresh();
                    });
                }
                editor.on('cursorActivity', markEditHelpRowForCursor);
                editor.on('change', function (cm) {
                    cm.save();
                    $textarea.trigger('input');
                    updateMacroAutocompleteForCodeMirror(cm);
                });
                // 자동완성이 떠 있으면 Tab·Enter·화살표는 자동완성 것이다. CodeMirror는 등록
                // 순서대로 keydown 핸들러를 부르므로 이 핸들러가 AhaWiki.Editor보다 먼저 등록돼야
                // 한다. 반대 순서였을 때는 ` * [JIH|]`에서 Tab을 누르면 AhaWiki.Editor의 리스트
                // 들여쓰기가 먼저 줄 앞에 한 칸을 넣어 뒤 글자를 전부 한 칸씩 밀어 놓고, 그 다음
                // 자동완성이 밀리기 전 좌표로 치환해서 `  * JIH0H]`가 됐다.
                editor.on('keydown', function (cm, e) { takeAutocompleteKey(e); });
                AhaWiki.Editor.addCodeMirrorEventListener(editor, { skipWhen: autocompleteOwnsKey });
                editor.on('blur', function () {
                    setTimeout(hideMacroAutocomplete, 120);
                });
                editor.on('cursorActivity', function () {
                    scrollPreviewToCurrentLine();
                });
            }

            $textarea.on('input click keyup', function () {
                updateMacroAutocompleteForTextarea();
            });
            $textarea.on('click keyup', function () {
                scrollPreviewToCurrentLine();
            });
            $textarea.on('keydown', function (e) { takeAutocompleteKey(e); });
            // CodeMirror가 없을 때의 경로.
            AhaWiki.Editor.addEventListener('textarea[name=text]', { skipWhen: autocompleteOwnsKey });
            $textarea.on('blur', function () {
                setTimeout(hideMacroAutocomplete, 120);
            });
            $(window).on('resize', hideMacroAutocomplete);
            $(document).on('scroll click', function (e) {
                if (!$(e.target).closest('#macroAutocomplete').length && !$(e.target).closest('.CodeMirror, textarea[name=text]').length) {
                    hideMacroAutocomplete();
                }
            });

            function clamp(min, value, max) {
                return Math.max(min, Math.min(value, max));
            }

            // The cursor's line in what the editor holds, counted from 1, as the preview counts the
            // lines of the text it was sent, the `#!` lines at its top aside: in a partial edit that is
            // the section alone, and Wiki.preview draws it as it is, whatever lineStart says. From
            // 2026-05-31 (cea02106) to 2026-12-20 the section's first line was added here, so a
            // partial edit's preview followed a line below the cursor, or its last line -- found when
            // the preview got its folds, which open where it follows: the cursor on a `==>` section's
            // heading would have opened the section.
            function getCurrentEditorLine() {
                const cm = getEditor();
                if (cm) {
                    const cursor = cm.getCursor();
                    return (cursor ? cursor.line : 0) + 1;
                }
                const textarea = $textarea.get(0);
                if (!textarea)
                    return 1;
                const position = textarea.selectionStart || 0;
                const textUntilCursor = textarea.value.slice(0, position);
                return textUntilCursor.split('\n').length;
            }

            // The preview's nodes that say which line of the text they are from. Wiki text drawn inside
            // the text counts its own lines from 1 -- the contents box, what a macro makes, what stands
            // in a block -- and is left out. Until 2026-12-27 it was not, and the cursor on line 1 opened
            // a folded section further down for the first line of the [[Backlinks]] in it.
            function nodesOfTheText(previewPane) {
                // Not `.toc`: an author's `#!var class toc` puts the whole page in one.
                const nodes = previewPane.querySelectorAll('[data-line-start]:not(.tocBody *, .Macro *)');
                return Array.from(nodes).filter((node) => {
                    const lineStart = parseInt(node.getAttribute('data-line-start'), 10);
                    let block = node.parentElement.closest('.InterpreterRenderMetaWrapper');
                    // From the block's end on it is the text again: an #!Html block that opens a table
                    // and leaves it open has in it what comes after it.
                    while (block && lineStart >= parseInt(block.getAttribute('data-line-end') || '0', 10))
                        block = block.parentElement.closest('.InterpreterRenderMetaWrapper');
                    return !block;
                });
            }

            function scrollPreviewToCurrentLine() {
                if ($ganttInlineEditor.hasClass('visible')) return; // 간트 에디터 활성 중엔 scrollPreviewToGanttRow가 담당
                // Once a line has come or gone, the preview's numbers are another text's until it is
                // drawn again, a moment later. Until 2026-12-27 it was followed by them all the same,
                // and a line added at the end of a section opened the section after it.
                if (countLines(readSource()).all !== previewLines.all) return;
                const line = getCurrentEditorLine() - previewLines.directives;
                const previewPane = document.querySelector('.previewPane');
                if (!previewPane)
                    return;
                const $previewPane = $(previewPane);
                const lineTaggedNodes = nodesOfTheText(previewPane);
                if (!lineTaggedNodes.length)
                    return;

                const candidates = lineTaggedNodes
                    .map((node) => {
                        const lineStart = parseInt(node.getAttribute('data-line-start') || '0', 10);
                        const rawLineEnd = parseInt(node.getAttribute('data-line-end') || '0', 10);
                        if (!Number.isFinite(lineStart))
                            return null;
                        const lineEnd = Number.isFinite(rawLineEnd) && rawLineEnd > lineStart ? rawLineEnd : lineStart + 1;
                        return {
                            node,
                            lineStart,
                            lineEnd,
                            span: Math.max(1, lineEnd - lineStart),
                            isRangeWrapper: node.classList.contains('InterpreterRenderMetaWrapper')
                        };
                    })
                    .filter(Boolean);

                // What is being written is shown: the section the cursor is in, which is that of the last
                // thing drawn from its line or a line above, is held open with those around it, and the
                // others are as they are written or as the reader left them. On a heading's own line its
                // section is one of the others, so `==>` is seen folded as it is written.
                if (previewFolds) {
                    const last = candidates.filter((item) => item.lineStart <= line).pop();
                    previewFolds.follow(last && last.node, { keepOwnFold: !!last && last.lineStart === line });
                }

                const containing = candidates
                    .filter((item) => item.lineStart <= line && line < item.lineEnd)
                    .sort((a, b) => (a.span - b.span) || (b.isRangeWrapper - a.isRangeWrapper))[0];
                const nearest = candidates.sort((a, b) => Math.abs(a.lineStart - line) - Math.abs(b.lineStart - line))[0];
                const target = (containing || nearest || {}).node;
                // What is not drawn is nowhere to scroll to.
                if (!target || !target.getClientRects().length)
                    return;

                const targetRect = target.getBoundingClientRect();
                const paneRect = previewPane.getBoundingClientRect();
                const targetTop = targetRect.top - paneRect.top + previewPane.scrollTop;
                const targetHeight = targetRect.height || 0;
                const paneHeight = previewPane.clientHeight || 0;
                const nextScrollTop = Math.max(0, targetTop - ((paneHeight - targetHeight) / 2));

                $previewPane.stop(true).animate({ scrollTop: nextScrollTop }, 260, 'swing');
                target.classList.remove('previewSyncBlink');
                void target.offsetWidth;
                target.classList.add('previewSyncBlink');
            }

            window.AhaWikiSyncPreviewScrollNow = scrollPreviewToCurrentLine;

            $textarea.bind('input cut paste keydown keyup keypress blur change', function () {
                if(timer) {
                    clearTimeout(timer);
                    timer = null;
                }

                timer = setTimeout(preview, clamp(200, this.value.length, 1000))
            });

            $('.checkboxWrap').off('change').on('change', function () {
                const cm = getEditor();
                if (cm) {
                    cm.setOption('lineWrapping', $(this).prop('checked'));
                    return;
                }
                $textarea.css('white-space', $(this).prop('checked') ? 'inherit' : 'pre');
            }).trigger('change');

            $('[name=saveSenderId]').val(window.AhaWiki.SenderId.get());

            $('.form').on('submit', function () {
                syncEditorToTextarea();
            });
            preview();
            openGrid();
            showGridSwitch();
            const editDraft = window.AhaWiki.EditDraft.watch({
                form: $form.get(0),
                pageName: AhaWikiEditConfig.pageName,
                getText: readSource,
                // An open grid shows the text it was opened with, and would write that back.
                setText: function (text) {
                    closeGrid();
                    writeSource(text);
                    if (!openGrid() && getEditor())
                        getEditor().focus();
                },
                say: editText,
                onNote: adjustEditorLayoutHeight
            });
        });

        $(function () {
            const wikipediaToSchema = window.AhaWiki.WikipediaToSchema;
            const convertWikipediaToSchemaOrg = wikipediaToSchema.convertWikipediaToSchemaOrg;
            $('.fetchInfoBoxFromWikipedia').click(e => {
                (async e => {
                    const page = prompt('Enter the Wikipedia page name', AhaWikiEditConfig.pageName);
                    if (!page)
                        return false;

                    AhaWiki.Loader.open();
                    const arrayResult = (await Promise.all(['en', 'ko'/*, 'ja'*/].map(async lang => ({
                        lang,
                        arrayArrayValue: await wikipediaToSchema.fetchInfoBoxFromWikipedia(lang, page),
                    }))).finally(() => AhaWiki.Loader.close()))
                        .filter(v => v.arrayArrayValue && Array.isArray(v.arrayArrayValue))
                        .map(v => ({...v, content: convertWikipediaToSchemaOrg(v.arrayArrayValue)}))
                        .filter(v => v.content);

                    if(!arrayResult.length) {
                        alert(editText('infoBox.notFound'));
                        return false;
                    }

                    // The class comes from Wikidata when it has a direct schema.org equivalent for
                    // what the article is; otherwise the argument stays empty for the author to
                    // fill, as it always was. One item serves every language edition, so the
                    // first edition that resolves is enough.
                    let wikidata = {item: null, classes: []};
                    for (const v of arrayResult) {
                        wikidata = await wikipediaToSchema.fetchSchemaClassesFromWikidata(v.lang, page);
                        if (wikidata.item)
                            break;
                    }
                    const classArgument = wikidata.classes.length ? ' ' + wikidata.classes.join(' ') : '';
                    const wikidataLine = wikidata.item ? `# Wikidata\t${wikipediaToSchema.getUrlWikidata(wikidata.item)}\n` : '';

                    const schemaText = arrayResult
                        .map(v => `
[[[#!Schema${classArgument}
${v.content}
${wikidataLine}# API URL\t${wikipediaToSchema.getApiUrlWikipedia(v.lang, page)}
sameAs\t${wikipediaToSchema.getUrlWikipedia(v.lang, page)}
]]]
                        `.trim() + '\n\n')
                                    .join('\n\n');
                    if (window.AhaWikiCodeMirrorEditor) {
                        window.AhaWikiCodeMirrorEditor.replaceSelection(schemaText, 'end');
                        window.AhaWikiCodeMirrorEditor.focus();
                        window.AhaWikiCodeMirrorEditor.save();
                        $('textarea[name=text]').change();
                    } else {
                        $('textarea[name=text]').insertAtCaret(schemaText).change();
                    }
                    return false;
                })(e)
                return false;
            });
        });
