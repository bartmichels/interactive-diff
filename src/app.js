const TEXT_NAMESPACE = 'urn:oasis:names:tc:opendocument:xmlns:text:1.0';
const TABLE_NAMESPACE = 'urn:oasis:names:tc:opendocument:xmlns:table:1.0';
const OFFICE_NAMESPACE = 'urn:oasis:names:tc:opendocument:xmlns:office:1.0';
const STYLE_NAMESPACE = 'urn:oasis:names:tc:opendocument:xmlns:style:1.0';

const INDEX_ELEMENT_NAMES = new Set([
  'table-of-content', 'table-index', 'illustration-index',
  'object-index', 'user-index', 'alphabetical-index', 'bibliography',
]);
const LATIN_LETTERS = 'abcdefghijklmnopqrstuvwxyz';
const ROMAN_NUMERALS = [
  [1000, 'm'], [900, 'cm'], [500, 'd'], [400, 'cd'], [100, 'c'], [90, 'xc'],
  [50, 'l'], [40, 'xl'], [10, 'x'], [9, 'ix'], [5, 'v'], [4, 'iv'], [1, 'i'],
];

function toRomanNumeral(value) {
  let remaining = value;
  let result = '';
  for (const [amount, numeral] of ROMAN_NUMERALS) {
    while (remaining >= amount) {
      result += numeral;
      remaining -= amount;
    }
  }
  return result;
}

function formatOrdinal(number, numberFormat) {
  if (numberFormat === 'a' || numberFormat === 'A') {
    let letters = '';
    let remaining = number;
    while (remaining > 0) {
      const index = (remaining - 1) % 26;
      letters = LATIN_LETTERS[index] + letters;
      remaining = Math.floor((remaining - 1) / 26);
    }
    return numberFormat === 'A' ? letters.toUpperCase() : letters;
  }
  if (numberFormat === 'i' || numberFormat === 'I') {
    const roman = toRomanNumeral(number);
    return numberFormat === 'I' ? roman.toUpperCase() : roman;
  }
  return String(number);
}

function findEndOfCentralDirectory(view) {
  const minimumOffset = Math.max(0, view.byteLength - 66000);
  for (let offset = view.byteLength - 22; offset >= minimumOffset; offset -= 1) {
    if (view.getUint32(offset, true) === 0x06054b50) return offset;
  }
  throw new Error('This file is not a valid .odt package.');
}

async function inflateRawBytes(bytes) {
  if (typeof DecompressionStream !== 'function') {
    throw new Error('This browser cannot unpack .odt files. Save both versions as plain text instead.');
  }
  const stream = new Blob([bytes]).stream().pipeThrough(new DecompressionStream('deflate-raw'));
  const buffer = await new Response(stream).arrayBuffer();
  return new Uint8Array(buffer);
}

async function readZipEntries(arrayBuffer, wantedNames) {
  const view = new DataView(arrayBuffer);
  const bytes = new Uint8Array(arrayBuffer);
  const decoder = new TextDecoder('utf-8');
  const endOffset = findEndOfCentralDirectory(view);
  const entryCount = view.getUint16(endOffset + 10, true);
  let offset = view.getUint32(endOffset + 16, true);
  const entries = new Map();

  for (let index = 0; index < entryCount; index += 1) {
    if (view.getUint32(offset, true) !== 0x02014b50) break;
    const compressionMethod = view.getUint16(offset + 10, true);
    const compressedSize = view.getUint32(offset + 20, true);
    const nameLength = view.getUint16(offset + 28, true);
    const extraLength = view.getUint16(offset + 30, true);
    const commentLength = view.getUint16(offset + 32, true);
    const localHeaderOffset = view.getUint32(offset + 42, true);
    const name = decoder.decode(bytes.subarray(offset + 46, offset + 46 + nameLength));
    if (wantedNames.includes(name)) {
      entries.set(name, { compressionMethod, compressedSize, localHeaderOffset });
    }
    offset += 46 + nameLength + extraLength + commentLength;
  }

  const contents = new Map();
  for (const [name, entry] of entries) {
    const headerOffset = entry.localHeaderOffset;
    if (view.getUint32(headerOffset, true) !== 0x04034b50) continue;
    const localNameLength = view.getUint16(headerOffset + 26, true);
    const localExtraLength = view.getUint16(headerOffset + 28, true);
    const dataStart = headerOffset + 30 + localNameLength + localExtraLength;
    const rawBytes = bytes.subarray(dataStart, dataStart + entry.compressedSize);
    const plainBytes = entry.compressionMethod === 0 ? rawBytes : await inflateRawBytes(rawBytes);
    contents.set(name, decoder.decode(plainBytes));
  }
  return contents;
}

function isIgnoredElement(element) {
  if (element.namespaceURI === OFFICE_NAMESPACE && element.localName === 'annotation') return true;
  if (element.namespaceURI === TEXT_NAMESPACE && element.localName === 'tracked-changes') return true;
  return false;
}

function inlineTextOf(node) {
  if (node.nodeType === Node.TEXT_NODE) return node.nodeValue;
  if (node.nodeType !== Node.ELEMENT_NODE) return '';
  if (isIgnoredElement(node)) return '';
  if (node.namespaceURI === TEXT_NAMESPACE) {
    if (node.localName === 'tab' || node.localName === 'line-break') return ' ';
    if (node.localName === 's') {
      const repeat = Number(node.getAttributeNS(TEXT_NAMESPACE, 'c') || '1');
      return ' '.repeat(Number.isFinite(repeat) ? repeat : 1);
    }
  }
  let text = '';
  for (const child of node.childNodes) text += inlineTextOf(child);
  return text;
}

function readListLevelFormats(documents) {
  const formats = new Map();
  for (const xmlDocument of documents) {
    if (xmlDocument === null) continue;
    const listStyles = xmlDocument.getElementsByTagNameNS(TEXT_NAMESPACE, 'list-style');
    for (const listStyle of listStyles) {
      const styleName = listStyle.getAttributeNS(STYLE_NAMESPACE, 'name');
      if (!styleName) continue;
      const levels = new Map();
      for (const levelStyle of listStyle.children) {
        const level = Number(levelStyle.getAttributeNS(TEXT_NAMESPACE, 'level') || '1');
        if (levelStyle.localName === 'list-level-style-number') {
          levels.set(level, {
            kind: 'number',
            format: levelStyle.getAttributeNS(STYLE_NAMESPACE, 'num-format') || '1',
            prefix: levelStyle.getAttributeNS(STYLE_NAMESPACE, 'num-prefix') || '',
            suffix: levelStyle.getAttributeNS(STYLE_NAMESPACE, 'num-suffix') || '',
          });
        } else {
          levels.set(level, { kind: 'bullet' });
        }
      }
      formats.set(styleName, levels);
    }
  }
  return formats;
}

function appendLine(collector, text) {
  const collapsed = text.replace(/\s+/g, ' ').trim();
  if (collapsed) collector.lines.push(collapsed);
}

function walkDocumentElement(element, collector) {
  if (isIgnoredElement(element)) return;
  const namespace = element.namespaceURI;
  const name = element.localName;

  if (namespace === TEXT_NAMESPACE && INDEX_ELEMENT_NAMES.has(name)) {
    appendLine(collector, '[[ table of contents ]]');
    return;
  }

  if (namespace === TEXT_NAMESPACE && name === 'h') {
    const level = Number(element.getAttributeNS(TEXT_NAMESPACE, 'outline-level') || '1');
    const depth = Math.min(Math.max(Number.isFinite(level) ? level : 1, 1), 6);
    appendLine(collector, '#'.repeat(depth) + ' ' + inlineTextOf(element));
    return;
  }

  if (namespace === TEXT_NAMESPACE && name === 'p') {
    const body = inlineTextOf(element);
    const stack = collector.listStack;
    if (stack.length > 0) {
      const context = stack[stack.length - 1];
      const indent = '    '.repeat(stack.length - 1);
      if (context.marker !== null) {
        appendLine(collector, indent + context.marker + ' ' + body);
        context.marker = null;
      } else {
        appendLine(collector, indent + '    ' + body);
      }
      return;
    }
    appendLine(collector, body);
    return;
  }

  if (namespace === TEXT_NAMESPACE && name === 'list') {
    const stack = collector.listStack;
    const inheritedStyle = stack.length > 0 ? stack[stack.length - 1].styleName : null;
    stack.push({
      styleName: element.getAttributeNS(TEXT_NAMESPACE, 'style-name') || inheritedStyle,
      counter: 0,
      marker: null,
    });
    for (const child of element.children) walkDocumentElement(child, collector);
    stack.pop();
    return;
  }

  if (namespace === TEXT_NAMESPACE && (name === 'list-item' || name === 'list-header')) {
    const stack = collector.listStack;
    const context = stack[stack.length - 1];
    if (context !== undefined && name === 'list-item') {
      context.counter += 1;
      const levels = collector.listLevelFormats.get(context.styleName);
      const levelFormat = (levels && levels.get(stack.length)) || { kind: 'bullet' };
      if (levelFormat.kind === 'number') {
        const ordinal = formatOrdinal(context.counter, levelFormat.format);
        context.marker = (levelFormat.prefix || '') + ordinal + (levelFormat.suffix || '.');
      } else {
        context.marker = '-';
      }
    }
    for (const child of element.children) walkDocumentElement(child, collector);
    if (context !== undefined) context.marker = null;
    return;
  }

  if (namespace === TABLE_NAMESPACE && name === 'table') {
    const rows = element.getElementsByTagNameNS(TABLE_NAMESPACE, 'table-row');
    for (const row of rows) {
      const cells = [];
      for (const cell of row.children) {
        if (cell.localName !== 'table-cell') continue;
        cells.push(inlineTextOf(cell).replace(/\s+/g, ' ').trim());
      }
      if (cells.some((cell) => cell.length > 0)) appendLine(collector, cells.join(' | '));
    }
    return;
  }

  for (const child of element.children) walkDocumentElement(child, collector);
}

function parseXmlDocument(xmlText) {
  const parsed = new DOMParser().parseFromString(xmlText, 'application/xml');
  if (parsed.getElementsByTagName('parsererror').length > 0) {
    throw new Error('The document package could not be read.');
  }
  return parsed;
}

function extractOpenDocumentText(contentXml, stylesXml) {
  const contentDocument = parseXmlDocument(contentXml);
  const stylesDocument = stylesXml ? parseXmlDocument(stylesXml) : null;
  const collector = {
    lines: [],
    listStack: [],
    listLevelFormats: readListLevelFormats([contentDocument, stylesDocument]),
  };
  const bodyElements = contentDocument.getElementsByTagNameNS(OFFICE_NAMESPACE, 'body');
  const root = bodyElements.length > 0 ? bodyElements[0] : contentDocument.documentElement;
  walkDocumentElement(root, collector);
  if (collector.lines.length === 0) throw new Error('No readable text was found in this document.');
  return collector.lines.join('\n\n') + '\n';
}

function normalizePlainText(rawText) {
  const paragraphs = rawText
    .split(/\n\s*\n/)
    .map((block) => block.replace(/\s+/g, ' ').trim())
    .filter((block) => block.length > 0);
  if (paragraphs.length === 0) throw new Error('This file appears to be empty.');
  return paragraphs.join('\n\n') + '\n';
}

async function extractTextFromFile(file) {
  const extension = (file.name.match(/\.[^.]+$/) || [''])[0].toLowerCase();
  if (extension === '.doc' || extension === '.docx') {
    throw new Error('Word files are not supported. Save the document as .odt or plain text first.');
  }
  if (extension === '.odt' || extension === '.ott') {
    const buffer = await file.arrayBuffer();
    const entries = await readZipEntries(buffer, ['content.xml', 'styles.xml']);
    const contentXml = entries.get('content.xml');
    if (contentXml === undefined) throw new Error('This .odt package has no readable content.');
    return extractOpenDocumentText(contentXml, entries.get('styles.xml'));
  }
  return normalizePlainText(await file.text());
}

function countWords(text) {
  const trimmed = text.trim();
  return trimmed.length === 0 ? 0 : trimmed.split(/\s+/).length;
}

const elements = {
  stage: document.getElementById('stage'),
  toolbar: document.querySelector('.toolbar'),
  reportPanel: document.getElementById('reportPanel'),
  unified: document.getElementById('unified'),
  diffOutput: document.getElementById('diffOutput'),
  panes: document.getElementById('panes'),
  paneOld: document.getElementById('paneOld'),
  paneNew: document.getElementById('paneNew'),
  paneOldName: document.getElementById('paneOldName'),
  paneNewName: document.getElementById('paneNewName'),
  placeholderTemplate: document.getElementById('panePlaceholder'),
  busyTemplate: document.getElementById('busyIndicator'),
};

const filePickers = {
  old: {
    input: document.getElementById('inputOld'),
    pane: document.querySelector('.pane-old'),
    paneName: document.getElementById('paneOldName'),
    unifiedHalf: document.querySelector('.unified-head-half.is-old'),
    unifiedName: document.getElementById('unifiedOldName'),
  },
  new: {
    input: document.getElementById('inputNew'),
    pane: document.querySelector('.pane-new'),
    paneName: document.getElementById('paneNewName'),
    unifiedHalf: document.querySelector('.unified-head-half.is-new'),
    unifiedName: document.getElementById('unifiedNewName'),
  },
};

const EMPTY_PICKER_LABEL = 'Select or drop a file';

let comparisonIsRendered = false;

const documentState = { old: null, new: null };

const sensitivityControl = document.getElementById('settingSensitivity');
const segmentedGroups = Array.from(document.querySelectorAll('.segmented'));

function currentViewIsSplit() {
  return segmentedValue('settingView') === 'split';
}

function segmentedValue(groupId) {
  const selected = document.querySelector('#' + groupId + ' .segment.is-selected');
  return selected === null ? null : selected.dataset.value;
}

function readDiffSettings() {
  return {
    fullDiff: segmentedValue('settingScope') === 'full',
    charDiff: segmentedValue('settingDetail') === 'character',
    blockMinLength: Number(sensitivityControl.value),
  };
}

function applySegmentedChange(group) {
  if (group.id === 'settingUnchanged') {
    document.body.classList.toggle('dim-unchanged', segmentedValue('settingUnchanged') === 'dim');
    return;
  }
  compareWhenReady();
}

function setSegmentedValue(groupId, value) {
  const group = document.getElementById(groupId);
  if (group === null) return;
  const segment = group.querySelector('.segment[data-value="' + value + '"]');
  if (segment === null || segment.classList.contains('is-selected')) return;
  selectSegment(group, segment);
  writeUrlState();
}

function selectSegment(group, segment) {
  for (const option of group.querySelectorAll('.segment')) {
    const chosen = option === segment;
    option.classList.toggle('is-selected', chosen);
    option.setAttribute('aria-checked', String(chosen));
  }
}

for (const group of segmentedGroups) {
  group.addEventListener('click', (event) => {
    const segment = event.target.closest('.segment');
    if (segment === null || segment.classList.contains('is-selected')) return;
    selectSegment(group, segment);
    applySegmentedChange(group);
    writeUrlState();
  });
}

sensitivityControl.addEventListener('change', () => {
  compareWhenReady();
  writeUrlState();
});

function buildBusyIndicator(message, failed) {
  const indicator = elements.busyTemplate.content.firstElementChild.cloneNode(true);
  indicator.classList.toggle('is-error', failed);
  indicator.querySelector('.busy-text').textContent = message;
  return indicator;
}

function fillActiveContainersWith(buildContent) {
  for (const container of activeContainers()) container.replaceChildren(buildContent());
}

function showBusyIndicator(message) {
  const splitView = currentViewIsSplit();
  document.body.classList.toggle('split-view', splitView);
  elements.panes.classList.toggle('is-hidden', !splitView);
  elements.unified.classList.toggle('is-hidden', splitView);
  elements.panes.classList.add('is-picking');
  elements.diffOutput.classList.remove('is-picking');
  fillActiveContainersWith(() => buildBusyIndicator(message, false));
}

function setBusyMessage(message) {
  for (const text of document.querySelectorAll('.busy-text')) text.textContent = message;
}

function showError(message) {
  elements.diffOutput.classList.remove('is-picking');
  fillActiveContainersWith(() => buildBusyIndicator(message, true));
}

function nextPaint() {
  return new Promise((resolve) => {
    let settled = false;
    const finish = () => {
      if (settled) return;
      settled = true;
      resolve();
    };
    requestAnimationFrame(() => requestAnimationFrame(finish));
    window.setTimeout(finish, 150);
  });
}

function labelPicker(role, text, state) {
  const picker = filePickers[role];
  for (const label of [picker.paneName, picker.unifiedName]) {
    label.textContent = text;
    label.classList.toggle('is-empty', state === 'empty');
    label.classList.toggle('is-error', state === 'error');
  }
  picker.unifiedHalf.classList.toggle('has-file', state === 'file');
}

function describePicker(role) {
  const entry = documentState[role];
  if (entry === null) {
    labelPicker(role, EMPTY_PICKER_LABEL, 'empty');
    return;
  }
  labelPicker(role, entry.name, 'file');
}

function documentsAreComplete() {
  return documentState.old !== null && documentState.new !== null;
}

function buildPickerPlaceholder(role, text) {
  const placeholder = elements.placeholderTemplate.content.firstElementChild.cloneNode(true);
  placeholder.setAttribute('for', filePickers[role].input.id);
  placeholder.querySelector('.pane-placeholder-text').textContent = text;
  return placeholder;
}

function buildUnchangedDocument(text) {
  const fragment = document.createElement('div');
  fragment.className = 'wikEdDiffFragment';
  fragment.textContent = text;
  return fragment;
}

function showPickerState() {
  comparisonIsRendered = false;
  revealChrome();
  const splitView = currentViewIsSplit();
  document.body.classList.toggle('split-view', splitView);
  elements.panes.classList.toggle('is-hidden', !splitView);
  elements.panes.classList.add('is-picking');
  elements.unified.classList.toggle('is-hidden', splitView);
  if (!splitView) {
    elements.paneOld.replaceChildren();
    elements.paneNew.replaceChildren();
    elements.diffOutput.classList.add('is-picking');
    const pickers = document.createElement('div');
    pickers.className = 'unified-pickers';
    for (const role of ['old', 'new']) {
      const entry = documentState[role];
      pickers.append(buildPickerPlaceholder(role, entry === null ? EMPTY_PICKER_LABEL : entry.name));
    }
    elements.diffOutput.replaceChildren(pickers);
    return;
  }
  elements.diffOutput.replaceChildren();
  for (const role of ['old', 'new']) {
    const pane = role === 'old' ? elements.paneOld : elements.paneNew;
    const entry = documentState[role];
    if (entry === null) {
      pane.replaceChildren(buildPickerPlaceholder(role, EMPTY_PICKER_LABEL));
      continue;
    }
    pane.replaceChildren(buildUnchangedDocument(entry.text));
  }
}

async function loadFileIntoRole(role, file) {
  labelPicker(role, 'Reading ' + file.name + '…', 'file');
  try {
    const text = await extractTextFromFile(file);
    documentState[role] = { name: file.name, text, words: countWords(text) };
  } catch (error) {
    documentState[role] = null;
    labelPicker(role, error.message, 'error');
    showPickerState();
    return;
  }
  describePicker(role);
  await compareWhenReady();
}
function stampMoveMembers(block, mark, position, direction, containsEdit) {
  for (const member of [block, mark]) {
    if (member === null) continue;
    member.dataset.move = String(position);
    member.dataset.moveDirection = direction;
    member.dataset.moveEdited = String(containsEdit);
    member.setAttribute('tabindex', '0');
    delete member.dataset.minorMove;
  }
  block.dataset.moveRole = 'block';
  block.title = 'Moved block ' + position + (containsEdit ? ' — relocated and edited' : ' — relocated');
  if (mark !== null) {
    mark.dataset.moveRole = 'origin';
    mark.title = 'Block ' + position + ' stood here in the other version';
  }
}

function collectMoveCandidates(container, minimumWords) {
  const blocks = Array.from(container.querySelectorAll('[id^="wikEdDiffBlock"]'));
  const marks = new Map(
    Array.from(container.querySelectorAll('[id^="wikEdDiffMark"]'))
      .map((element) => [element.id.replace('wikEdDiffMark', ''), element])
  );
  const candidates = [];
  for (const block of blocks) {
    const identifier = block.id.replace('wikEdDiffBlock', '');
    const mark = marks.get(identifier) || null;
    const text = block.textContent.replace(/\s+/g, ' ').trim();
    const wordCount = text.length === 0 ? 0 : text.split(' ').length;
    if (wordCount < minimumWords) {
      block.dataset.minorMove = 'true';
      if (mark !== null) mark.dataset.minorMove = 'true';
      continue;
    }
    let direction = 'unknown';
    if (mark !== null) {
      const relation = block.compareDocumentPosition(mark);
      direction = (relation & Node.DOCUMENT_POSITION_PRECEDING) !== 0 ? 'later' : 'earlier';
    }
    candidates.push({
      block,
      mark,
      text,
      wordCount,
      direction,
      containsEdit: block.querySelector('.wikEdDiffInsert, .wikEdDiffDelete') !== null,
      preview: text.length > 110 ? text.slice(0, 110).trimEnd() + '…' : text,
    });
  }
  return candidates;
}

function annotateMoves(container, minimumWords) {
  const candidates = collectMoveCandidates(container, minimumWords);
  return candidates.map((candidate, index) => {
    const position = index + 1;
    stampMoveMembers(candidate.block, candidate.mark, position, candidate.direction, candidate.containsEdit);
    return {
      position,
      text: candidate.text,
      direction: candidate.direction,
      containsEdit: candidate.containsEdit,
      wordCount: candidate.wordCount,
      preview: candidate.preview,
    };
  });
}

function wordsOf(text) {
  return text.toLowerCase().match(/[\p{L}\p{N}]+/gu) || [];
}

function wordOverlapRatio(firstText, secondText) {
  const firstWords = wordsOf(firstText);
  const secondWords = wordsOf(secondText);
  if (firstWords.length === 0 || secondWords.length === 0) return 0;
  const remaining = new Map();
  for (const word of secondWords) remaining.set(word, (remaining.get(word) || 0) + 1);
  let shared = 0;
  for (const word of firstWords) {
    const available = remaining.get(word) || 0;
    if (available > 0) {
      remaining.set(word, available - 1);
      shared += 1;
    }
  }
  return shared / Math.max(firstWords.length, secondWords.length);
}

function commonPrefixLength(first, second) {
  const limit = Math.min(first.length, second.length);
  let index = 0;
  while (index < limit && first[index] === second[index]) index += 1;
  return index;
}

function annotateCounterpartMoves(container, minimumWords, canonicalEntries) {
  const candidates = collectMoveCandidates(container, minimumWords);
  const taken = new Set();
  for (const candidate of candidates) {
    let bestEntry = null;
    let bestScore = 0;
    for (const entry of canonicalEntries) {
      if (taken.has(entry.position)) continue;
      const score = commonPrefixLength(candidate.text, entry.text);
      if (score > bestScore) {
        bestScore = score;
        bestEntry = entry;
      }
    }
    const required = Math.min(20, Math.max(6, Math.floor(candidate.text.length * 0.5)));
    if (bestEntry === null || bestScore < required) {
      let similarEntry = null;
      let similarity = 0;
      for (const entry of canonicalEntries) {
        if (taken.has(entry.position)) continue;
        const overlap = wordOverlapRatio(candidate.text, entry.text);
        if (overlap > similarity) {
          similarity = overlap;
          similarEntry = entry;
        }
      }
      if (similarEntry !== null && similarity >= 0.45) {
        taken.add(similarEntry.position);
        stampMoveMembers(candidate.block, candidate.mark, similarEntry.position, candidate.direction, candidate.containsEdit);
        continue;
      }
      candidate.block.dataset.minorMove = 'true';
      if (candidate.mark !== null) candidate.mark.dataset.minorMove = 'true';
      continue;
    }
    taken.add(bestEntry.position);
    stampMoveMembers(candidate.block, candidate.mark, bestEntry.position, candidate.direction, candidate.containsEdit);
  }
}

function caretAtPoint(x, y) {
  if (typeof document.caretRangeFromPoint === 'function') {
    const range = document.caretRangeFromPoint(x, y);
    return range === null ? null : { node: range.startContainer, offset: range.startOffset };
  }
  if (typeof document.caretPositionFromPoint === 'function') {
    const position = document.caretPositionFromPoint(x, y);
    return position === null ? null : { node: position.offsetNode, offset: position.offset };
  }
  return null;
}

function collectTextPositions(root) {
  const walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT, {
    acceptNode(node) {
      const parent = node.parentElement;
      if (parent === null) return NodeFilter.FILTER_REJECT;
      if (parent.closest('.wikEdDiffDelete') !== null) return NodeFilter.FILTER_REJECT;
      if (parent.offsetParent === null) return NodeFilter.FILTER_REJECT;
      return NodeFilter.FILTER_ACCEPT;
    },
  });
  const positions = [];
  let normalized = '';
  let previousWasSpace = true;
  while (walker.nextNode()) {
    const node = walker.currentNode;
    const value = node.nodeValue;
    for (let offset = 0; offset < value.length; offset += 1) {
      const character = value[offset];
      if (/\s/.test(character)) {
        if (previousWasSpace) continue;
        normalized += ' ';
        previousWasSpace = true;
      } else {
        normalized += character;
        previousWasSpace = false;
      }
      positions.push({ node, offset });
    }
  }
  return { normalized, positions };
}

function renderedNewSideContainer() {
  if (!comparisonIsRendered) return null;
  if (!elements.panes.classList.contains('is-hidden') && elements.paneNew.firstElementChild !== null) return elements.paneNew;
  if (elements.diffOutput.firstElementChild !== null) return elements.diffOutput;
  return null;
}

function firstPositionAtOrAfterCaret(positions, caret) {
  const exact = positions.findIndex((position) => position.node === caret.node && position.offset >= caret.offset);
  if (exact !== -1) return exact;
  for (let index = 0; index < positions.length; index += 1) {
    if (index > 0 && positions[index].node === positions[index - 1].node) continue;
    const relation = caret.node.compareDocumentPosition(positions[index].node);
    if ((relation & Node.DOCUMENT_POSITION_FOLLOWING) !== 0) return index;
  }
  return -1;
}

function captureReadingAnchor() {
  const container = renderedNewSideContainer();
  if (container === null) return null;
  const containerRectangle = container.getBoundingClientRect();
  const paddingTop = Number.parseFloat(window.getComputedStyle(container).paddingTop) || 0;
  const anchorY = containerRectangle.top + paddingTop + 10;
  if (anchorY < 0 || anchorY > window.innerHeight) return null;
  const caret = caretAtPoint(containerRectangle.left + containerRectangle.width / 2, anchorY);
  if (caret === null || caret.node.nodeType !== Node.TEXT_NODE) return null;
  if (!container.contains(caret.node)) return null;
  const { normalized, positions } = collectTextPositions(container);
  const index = firstPositionAtOrAfterCaret(positions, caret);
  if (index === -1) return null;
  const phrase = normalized.slice(index, index + 90).trim();
  if (phrase.length < 12) return null;
  return { phrase, offsetFromTop: anchorY - containerRectangle.top };
}

function locatePhrase(container, phrase) {
  const { normalized, positions } = collectTextPositions(container);
  let searchPhrase = phrase;
  let index = normalized.indexOf(searchPhrase);
  while (index === -1 && searchPhrase.length > 14) {
    searchPhrase = searchPhrase.slice(0, Math.floor(searchPhrase.length * 0.7));
    index = normalized.indexOf(searchPhrase);
  }
  if (index === -1) return null;
  const position = positions[index];
  const range = document.createRange();
  range.setStart(position.node, position.offset);
  range.setEnd(position.node, Math.min(position.offset + 1, position.node.nodeValue.length));
  return range;
}

function restoreReadingAnchor(anchor) {
  if (anchor === null) return;
  const container = renderedNewSideContainer();
  if (container === null) return;
  const range = locatePhrase(container, anchor.phrase);
  if (range === null) return;
  const rectangle = range.getBoundingClientRect();
  const containerRectangle = container.getBoundingClientRect();
  const offsetInsideContainer = Math.min(Math.max(16, anchor.offsetFromTop), container.clientHeight * 0.6);
  container.scrollTop += Math.round(rectangle.top - (containerRectangle.top + offsetInsideContainer));
}

function activeContainers() {
  return currentViewIsSplit() ? [elements.paneOld, elements.paneNew] : [elements.diffOutput];
}

function membersOfMove(position) {
  const selector = '[data-move="' + position + '"]';
  return activeContainers().flatMap((container) => Array.from(container.querySelectorAll(selector)));
}

function setMoveActive(position, active) {
  for (const member of membersOfMove(position)) member.classList.toggle('is-active', active);
}

function flashElement(element) {
  element.classList.remove('is-target');
  void element.offsetWidth;
  element.classList.add('is-target');
  window.setTimeout(() => element.classList.remove('is-target'), 2000);
}

function wireMoveHovering(container) {
  for (const member of container.querySelectorAll('[data-move-role]')) {
    const position = member.dataset.move;
    member.addEventListener('mouseenter', () => setMoveActive(position, true));
    member.addEventListener('mouseleave', () => setMoveActive(position, false));
    member.addEventListener('focus', () => setMoveActive(position, true));
    member.addEventListener('blur', () => setMoveActive(position, false));
  }
}

function scrollWithinContainer(container, element) {
  const maximumScroll = container.scrollHeight - container.clientHeight;
  if (maximumScroll <= 0) return;
  const containerRectangle = container.getBoundingClientRect();
  const elementRectangle = element.getBoundingClientRect();
  const offset = (elementRectangle.top - containerRectangle.top) - (container.clientHeight - elementRectangle.height) / 2;
  const target = Math.max(0, Math.min(container.scrollTop + offset, maximumScroll));
  container.scrollTo({ top: target, behavior: scrollBehavior() });
}

function removeInlineHandlers(container) {
  for (const element of container.querySelectorAll('[onmouseover]')) element.removeAttribute('onmouseover');
}

async function compareWhenReady() {
  if (!documentsAreComplete()) {
    showPickerState();
    return;
  }

  const oldWords = documentState.old.words;
  const newWords = documentState.new.words;
  const readingAnchor = captureReadingAnchor();
  const splitView = currentViewIsSplit();

  chromeUpdatesSuspended = true;
  cancelChromeSnap();
  showBusyIndicator('Comparing ' + oldWords.toLocaleString() + ' words against ' + newWords.toLocaleString() + '…');
  await nextPaint();

  try {
    const diffSettings = readDiffSettings();
    const runDiff = (first, second) => {
      window.wikEdDiffConfig = Object.assign({
        stylesheet: '',
        showBlockMoves: true,
        coloredBlocks: true,
        recursiveDiff: true,
        repeatedDiff: true,
        unlinkBlocks: true,
        timer: false,
        debug: false,
        unitTesting: false,
      }, diffSettings);
      return new WikEdDiff().diff(first, second);
    };

    const everythingIsUnchanged = diffSettings.fullDiff === true && documentState.old.text === documentState.new.text;
    const forwardMarkup = everythingIsUnchanged ? null : runDiff(documentState.old.text, documentState.new.text);
    const reverseMarkup = splitView && !everythingIsUnchanged ? runDiff(documentState.new.text, documentState.old.text) : null;

    setBusyMessage('Rendering…');
    await nextPaint();

    document.body.classList.toggle('split-view', splitView);
    if (splitView) {
      elements.diffOutput.replaceChildren();
      elements.unified.classList.add('is-hidden');
      if (everythingIsUnchanged) {
        elements.paneOld.replaceChildren(buildUnchangedDocument(documentState.old.text));
        elements.paneNew.replaceChildren(buildUnchangedDocument(documentState.new.text));
      } else {
        elements.paneNew.innerHTML = forwardMarkup;
        elements.paneOld.innerHTML = reverseMarkup;
        removeInlineHandlers(elements.paneNew);
        removeInlineHandlers(elements.paneOld);
        const moveEntries = annotateMoves(elements.paneNew, diffSettings.blockMinLength);
        annotateCounterpartMoves(elements.paneOld, diffSettings.blockMinLength, moveEntries);
        wireMoveHovering(elements.paneNew);
        wireMoveHovering(elements.paneOld);
      }
      elements.panes.classList.remove('is-hidden');
      elements.panes.classList.remove('is-picking');
      elements.paneOldName.textContent = documentState.old.name;
      elements.paneNewName.textContent = documentState.new.name;
    } else {
      elements.paneOld.replaceChildren();
      elements.paneNew.replaceChildren();
      elements.panes.classList.add('is-hidden');
      elements.panes.classList.remove('is-picking');
      elements.unified.classList.remove('is-hidden');
      elements.diffOutput.classList.remove('is-picking');
      if (everythingIsUnchanged) {
        elements.diffOutput.replaceChildren(buildUnchangedDocument(documentState.new.text));
      } else {
        elements.diffOutput.innerHTML = forwardMarkup;
        removeInlineHandlers(elements.diffOutput);
        annotateMoves(elements.diffOutput, diffSettings.blockMinLength);
        wireMoveHovering(elements.diffOutput);
      }
    }

    comparisonIsRendered = true;
    measureToolbarHiddenLimit();
    applyChromeReveal();
    if (splitView) {
      buildPaneLinePairs();
      positionScrollSyncIndicator();
    }
    restoreReadingAnchor(readingAnchor);
    writeUrlState();
  } catch (error) {
    showPickerState();
    showError(error.message);
  } finally {
    syncChromeScrollBaselines();
    const resumeChromeUpdates = () => {
      syncChromeScrollBaselines();
      chromeUpdatesSuspended = false;
    };
    window.requestAnimationFrame(resumeChromeUpdates);
    window.setTimeout(resumeChromeUpdates, 120);
  }
}

for (const role of ['old', 'new']) {
  const picker = filePickers[role];
  picker.input.addEventListener('change', async () => {
    const file = picker.input.files[0];
    picker.input.value = '';
    if (file !== undefined) await loadFileIntoRole(role, file);
  });
  for (const target of [picker.pane]) {
    target.addEventListener('dragover', (event) => {
      event.preventDefault();
      target.classList.add('is-dragover');
    });
    target.addEventListener('dragleave', () => target.classList.remove('is-dragover'));
    target.addEventListener('drop', async (event) => {
      event.preventDefault();
      target.classList.remove('is-dragover');
      const file = event.dataTransfer.files[0];
      if (file !== undefined) await loadFileIntoRole(role, file);
    });
  }
}

function roleForUnifiedDrop(event) {
  const bounds = elements.unified.getBoundingClientRect();
  return event.clientX < bounds.left + bounds.width / 2 ? 'old' : 'new';
}

function highlightUnifiedDropTarget(role) {
  for (const candidate of ['old', 'new']) {
    const isTarget = candidate === role;
    filePickers[candidate].unifiedHalf.classList.toggle('is-dragover', isTarget);
    const placeholder = elements.diffOutput.querySelector('.pane-placeholder[for="' + filePickers[candidate].input.id + '"]');
    if (placeholder !== null) placeholder.classList.toggle('is-dragover', isTarget);
  }
}

elements.unified.addEventListener('dragover', (event) => {
  event.preventDefault();
  highlightUnifiedDropTarget(roleForUnifiedDrop(event));
});

elements.unified.addEventListener('dragleave', (event) => {
  if (elements.unified.contains(event.relatedTarget)) return;
  highlightUnifiedDropTarget(null);
});

elements.unified.addEventListener('drop', async (event) => {
  event.preventDefault();
  const role = roleForUnifiedDrop(event);
  highlightUnifiedDropTarget(null);
  const file = event.dataTransfer.files[0];
  if (file !== undefined) await loadFileIntoRole(role, file);
});

for (const ignoredDragEvent of ['dragover', 'drop']) {
  window.addEventListener(ignoredDragEvent, (event) => event.preventDefault());
}

async function swapDocumentRoles() {
  const previousOld = documentState.old;
  documentState.old = documentState.new;
  documentState.new = previousOld;
  describePicker('old');
  describePicker('new');
  await compareWhenReady();
}

for (const button of document.querySelectorAll('.swap')) {
  button.addEventListener('click', swapDocumentRoles);
}

const reducedMotionQuery = window.matchMedia('(prefers-reduced-motion: reduce)');

function scrollBehavior() {
  return reducedMotionQuery.matches ? 'auto' : 'smooth';
}

let scrollSyncIsEnabled = true;

function scrollSyncEnabled() {
  return scrollSyncIsEnabled;
}

function setScrollSyncEnabled(enabled) {
  if (scrollSyncIsEnabled === enabled) return;
  scrollSyncIsEnabled = enabled;
  refreshScrollSyncIndicator();
  writeUrlState();
}

const paneLink = document.getElementById('paneLink');

const NAMES_HEIGHT = Number.parseFloat(window.getComputedStyle(document.documentElement).getPropertyValue('--names-height')) || 0;

let toolbarHiddenLimit = 0;
let chromeHiddenAmount = 0;
let chromeDrivingContainer = null;
let chromeDrivingDeadline = 0;
let chromeUpdatesSuspended = false;
let chromeSnapTimer = 0;
let chromeSnapAnimation = 0;

const CHROME_SNAP_DELAY = 140;
const CHROME_SNAP_DURATION = 180;
const lastKnownScrollTops = new WeakMap();

function measureToolbarHiddenLimit() {
  const alreadyHidden = Math.min(chromeHiddenAmount, toolbarHiddenLimit);
  const restingTop = elements.toolbar.getBoundingClientRect().top + alreadyHidden;
  toolbarHiddenLimit = elements.toolbar.offsetHeight + restingTop;
}

function applyChromeReveal() {
  chromeHiddenAmount = Math.max(0, Math.min(chromeHiddenAmount, toolbarHiddenLimit + NAMES_HEIGHT));
  const toolbarHidden = Math.min(chromeHiddenAmount, toolbarHiddenLimit);
  const namesHidden = Math.min(Math.max(chromeHiddenAmount - toolbarHiddenLimit, 0), NAMES_HEIGHT);
  const rootStyle = document.documentElement.style;
  rootStyle.setProperty('--toolbar-hidden', toolbarHidden + 'px');
  rootStyle.setProperty('--names-progress', String(1 - namesHidden / NAMES_HEIGHT));
  document.body.classList.toggle('names-hidden', namesHidden >= NAMES_HEIGHT);
  positionScrollSyncIndicator();
}

function revealChrome() {
  cancelChromeSnap();
  chromeHiddenAmount = 0;
  applyChromeReveal();
}

function containerDrivesChromeReveal(container) {
  if (hoveredPane !== null && container !== elements.diffOutput) return hoveredPane === container;
  const now = performance.now();
  if (chromeDrivingContainer !== null && chromeDrivingContainer !== container && now < chromeDrivingDeadline) return false;
  chromeDrivingContainer = container;
  chromeDrivingDeadline = now + 200;
  return true;
}

function nearestChromeRestingAmount() {
  const stops = [0, toolbarHiddenLimit, toolbarHiddenLimit + NAMES_HEIGHT];
  return stops.reduce((best, stop) => (Math.abs(stop - chromeHiddenAmount) < Math.abs(best - chromeHiddenAmount) ? stop : best));
}

function cancelChromeSnap() {
  window.clearTimeout(chromeSnapTimer);
  window.cancelAnimationFrame(chromeSnapAnimation);
}

function animateChromeTowards(target) {
  cancelChromeSnap();
  if (reducedMotionQuery.matches) {
    chromeHiddenAmount = target;
    applyChromeReveal();
    return;
  }
  const start = chromeHiddenAmount;
  const startedAt = performance.now();
  const step = (now) => {
    const progress = Math.min(1, (now - startedAt) / CHROME_SNAP_DURATION);
    const eased = progress * (2 - progress);
    chromeHiddenAmount = start + (target - start) * eased;
    applyChromeReveal();
    if (progress < 1) chromeSnapAnimation = window.requestAnimationFrame(step);
  };
  chromeSnapAnimation = window.requestAnimationFrame(step);
}

function scheduleChromeSnap() {
  window.clearTimeout(chromeSnapTimer);
  chromeSnapTimer = window.setTimeout(() => animateChromeTowards(nearestChromeRestingAmount()), CHROME_SNAP_DELAY);
}

function syncChromeScrollBaselines() {
  for (const container of [elements.paneOld, elements.paneNew, elements.diffOutput]) {
    lastKnownScrollTops.set(container, container.scrollTop);
  }
}

function updateChromeRevealFromScroll(container) {
  const previous = lastKnownScrollTops.has(container) ? lastKnownScrollTops.get(container) : 0;
  const current = container.scrollTop;
  lastKnownScrollTops.set(container, current);
  if (chromeUpdatesSuspended) return;
  if (current <= 0) {
    revealChrome();
    return;
  }
  if (current >= container.scrollHeight - container.clientHeight - 1) return;
  const delta = current - previous;
  if (delta === 0) return;
  cancelChromeSnap();
  chromeHiddenAmount += delta;
  applyChromeReveal();
  scheduleChromeSnap();
}

elements.diffOutput.addEventListener('scroll', () => {
  if (!comparisonIsRendered) return;
  if (containerDrivesChromeReveal(elements.diffOutput)) updateChromeRevealFromScroll(elements.diffOutput);
}, { passive: true });

function positionScrollSyncIndicator() {
  if (elements.panes.classList.contains('is-hidden')) return;
  const panesRectangle = elements.panes.getBoundingClientRect();
  const visibleTop = Math.max(panesRectangle.top, 0);
  const visibleBottom = Math.min(panesRectangle.bottom, window.innerHeight);
  if (visibleBottom <= visibleTop) return;
  const centreWithinPanes = (visibleTop + visibleBottom) / 2 - panesRectangle.top;
  paneLink.style.top = Math.round(centreWithinPanes - paneLink.offsetHeight / 2) + 'px';
}

window.addEventListener('resize', () => {
  measureToolbarHiddenLimit();
  applyChromeReveal();
});

function refreshScrollSyncIndicator() {
  const linked = scrollSyncEnabled();
  paneLink.classList.toggle('is-linked', linked);
  paneLink.setAttribute('aria-pressed', String(linked));
  paneLink.title = linked ? 'Scroll sync on' : 'Scroll sync off';
}

paneLink.addEventListener('click', () => {
  setScrollSyncEnabled(!scrollSyncEnabled());
});

const MINIMUM_SYNC_LINE_LENGTH = 6;
const MINIMUM_SYNC_LINE_SIMILARITY = 0.5;

let paneLinePairs = [];
let paneLinePairsAreCurrent = false;
let hoveredPane = null;
let hoveredPointerY = null;
let followerAdjustmentDeadline = 0;

function lineExtentWithinPane(pane, line) {
  const range = document.createRange();
  range.setStart(line.position.node, line.position.offset);
  range.setEnd(line.endPosition.node, Math.min(line.endPosition.offset + 1, line.endPosition.node.nodeValue.length));
  const rectangle = range.getBoundingClientRect();
  const paneTop = pane.getBoundingClientRect().top - pane.scrollTop;
  return { top: Math.round(rectangle.top - paneTop), bottom: Math.round(rectangle.bottom - paneTop) };
}

function collectSyncLines(container) {
  const walker = document.createTreeWalker(container, NodeFilter.SHOW_TEXT, {
    acceptNode(node) {
      const parent = node.parentElement;
      if (parent === null) return NodeFilter.FILTER_REJECT;
      if (parent.closest('.wikEdDiffDelete') !== null) return NodeFilter.FILTER_REJECT;
      if (parent.offsetParent === null) return NodeFilter.FILTER_REJECT;
      return NodeFilter.FILTER_ACCEPT;
    },
  });
  const lines = [];
  let text = '';
  let startPosition = null;
  let endPosition = null;
  let touchesMovedBlock = false;
  const finishLine = () => {
    const normalized = text.replace(/\s+/g, ' ').trim();
    if (normalized.length >= MINIMUM_SYNC_LINE_LENGTH && startPosition !== null && !touchesMovedBlock) {
      lines.push({ text: normalized, position: startPosition, endPosition });
    }
    text = '';
    startPosition = null;
    endPosition = null;
    touchesMovedBlock = false;
  };
  while (walker.nextNode()) {
    const node = walker.currentNode;
    const value = node.nodeValue;
    const insideMovedBlock = node.parentElement.closest('[data-move]') !== null;
    for (let offset = 0; offset < value.length; offset += 1) {
      const character = value[offset];
      if (character === '\n') {
        finishLine();
        continue;
      }
      if (insideMovedBlock) touchesMovedBlock = true;
      if (!/\s/.test(character)) {
        if (startPosition === null) startPosition = { node, offset };
        endPosition = { node, offset };
      }
      text += character;
    }
  }
  finishLine();
  return lines;
}

function longestIncreasingSubsequence(values) {
  const previous = new Array(values.length).fill(-1);
  const tails = [];
  for (let index = 0; index < values.length; index += 1) {
    let low = 0;
    let high = tails.length;
    while (low < high) {
      const middle = (low + high) >> 1;
      if (values[tails[middle]] < values[index]) low = middle + 1;
      else high = middle;
    }
    if (low > 0) previous[index] = tails[low - 1];
    tails[low] = index;
  }
  const chain = [];
  let cursor = tails.length === 0 ? -1 : tails[tails.length - 1];
  while (cursor !== -1) {
    chain.push(cursor);
    cursor = previous[cursor];
  }
  return chain.reverse();
}

function uniqueLineIndexByText(lines) {
  const byText = new Map();
  for (let index = 0; index < lines.length; index += 1) {
    const existing = byText.get(lines[index].text);
    byText.set(lines[index].text, existing === undefined ? index : -1);
  }
  return byText;
}

function matchEditedLines(newLines, oldLines, newStart, newEnd, oldStart, oldEnd, collected) {
  let oldCursor = oldStart;
  for (let newIndex = newStart; newIndex < newEnd; newIndex += 1) {
    let bestIndex = -1;
    let bestScore = MINIMUM_SYNC_LINE_SIMILARITY;
    for (let oldIndex = oldCursor; oldIndex < oldEnd; oldIndex += 1) {
      const score = wordOverlapRatio(newLines[newIndex].text, oldLines[oldIndex].text);
      if (score > bestScore) {
        bestScore = score;
        bestIndex = oldIndex;
      }
    }
    if (bestIndex === -1) continue;
    collected.push({ newIndex, oldIndex: bestIndex });
    oldCursor = bestIndex + 1;
  }
}

function matchLinesInOrder(newLines, oldLines) {
  const uniqueOld = uniqueLineIndexByText(oldLines);
  const uniqueNew = uniqueLineIndexByText(newLines);
  const identical = [];
  for (let newIndex = 0; newIndex < newLines.length; newIndex += 1) {
    const text = newLines[newIndex].text;
    if (uniqueNew.get(text) !== newIndex) continue;
    const oldIndex = uniqueOld.get(text);
    if (oldIndex === undefined || oldIndex === -1) continue;
    identical.push({ newIndex, oldIndex });
  }
  const ordered = longestIncreasingSubsequence(identical.map((pair) => pair.oldIndex))
    .map((position) => identical[position]);
  const pairs = [];
  let previousNewIndex = -1;
  let previousOldIndex = -1;
  for (const anchor of ordered.concat([{ newIndex: newLines.length, oldIndex: oldLines.length }])) {
    matchEditedLines(newLines, oldLines, previousNewIndex + 1, anchor.newIndex, previousOldIndex + 1, anchor.oldIndex, pairs);
    if (anchor.newIndex < newLines.length) pairs.push(anchor);
    previousNewIndex = anchor.newIndex;
    previousOldIndex = anchor.oldIndex;
  }
  return pairs;
}

function buildPaneLinePairs() {
  paneLinePairs = [];
  paneLinePairsAreCurrent = false;
  if (elements.paneNew.firstElementChild === null || elements.paneOld.firstElementChild === null) return;
  if (elements.paneNew.offsetParent === null) return;
  paneLinePairsAreCurrent = true;
  const newLines = collectSyncLines(elements.paneNew);
  const oldLines = collectSyncLines(elements.paneOld);
  for (const pair of matchLinesInOrder(newLines, oldLines)) {
    const newExtent = lineExtentWithinPane(elements.paneNew, newLines[pair.newIndex]);
    const oldExtent = lineExtentWithinPane(elements.paneOld, oldLines[pair.oldIndex]);
    paneLinePairs.push({
      newOffset: newExtent.top,
      newBottom: newExtent.bottom,
      oldOffset: oldExtent.top,
      oldBottom: oldExtent.bottom,
    });
  }
}

function anchorPairNearestOffset(sourceKey, focusOffset) {
  if (paneLinePairs.length === 0) return null;
  let low = 0;
  let high = paneLinePairs.length;
  while (low < high) {
    const middle = (low + high) >> 1;
    if (paneLinePairs[middle][sourceKey] < focusOffset) low = middle + 1;
    else high = middle;
  }
  const firstBelowFocus = low < paneLinePairs.length ? paneLinePairs[low] : null;
  const lastAboveFocus = low > 0 ? paneLinePairs[low - 1] : null;
  if (firstBelowFocus === null) return lastAboveFocus;
  if (lastAboveFocus === null) return firstBelowFocus;
  return focusOffset - lastAboveFocus[sourceKey] <= firstBelowFocus[sourceKey] - focusOffset
    ? lastAboveFocus
    : firstBelowFocus;
}

function ensurePaneLinePairs() {
  if (paneLinePairs.length > 0 || paneLinePairsAreCurrent) return;
  buildPaneLinePairs();
}

function focusOffsetWithinPane(pane) {
  if (hoveredPointerY === null) return pane.scrollTop;
  const offsetWithinContent = hoveredPointerY - pane.getBoundingClientRect().top + pane.scrollTop;
  return Math.max(pane.scrollTop, Math.min(offsetWithinContent, pane.scrollTop + pane.clientHeight));
}

function followWithSynchronisedScroll(sourcePane, animateFollower) {
  ensurePaneLinePairs();
  const targetPane = sourcePane === elements.paneOld ? elements.paneNew : elements.paneOld;
  const sourceKey = sourcePane === elements.paneOld ? 'oldOffset' : 'newOffset';
  const targetKey = sourcePane === elements.paneOld ? 'newOffset' : 'oldOffset';
  const anchor = anchorPairNearestOffset(sourceKey, focusOffsetWithinPane(sourcePane));
  const desired = anchor === null ? 0 : anchor[targetKey] - (anchor[sourceKey] - sourcePane.scrollTop);
  const clamped = Math.max(0, Math.min(Math.round(desired), targetPane.scrollHeight - targetPane.clientHeight));
  if (Math.abs(clamped - targetPane.scrollTop) < 2) return;
  followerAdjustmentDeadline = performance.now() + 150;
  if (animateFollower === true) {
    targetPane.scrollTo({ top: clamped, behavior: scrollBehavior() });
    return;
  }
  targetPane.scrollTop = clamped;
}

for (const pane of [elements.paneOld, elements.paneNew]) {
  const trackPointer = (event) => {
    hoveredPane = pane;
    hoveredPointerY = event.clientY;
  };
  pane.addEventListener('pointerenter', trackPointer);
  pane.addEventListener('pointermove', trackPointer);
  pane.addEventListener('pointerdown', trackPointer);
  pane.addEventListener('wheel', trackPointer, { passive: true });
  pane.addEventListener('pointerleave', () => {
    if (hoveredPane !== pane) return;
    hoveredPane = null;
    hoveredPointerY = null;
  });
  pane.addEventListener('scroll', () => {
    if (!comparisonIsRendered) return;
    if (containerDrivesChromeReveal(pane)) updateChromeRevealFromScroll(pane);
    else lastKnownScrollTops.set(pane, pane.scrollTop);
    if (!currentViewIsSplit() || !scrollSyncEnabled()) return;
    if (hoveredPane !== null && hoveredPane !== pane) return;
    if (hoveredPane === null && performance.now() < followerAdjustmentDeadline) return;
    followWithSynchronisedScroll(pane, false);
  }, { passive: true });
}

for (const container of [elements.diffOutput, elements.paneOld, elements.paneNew]) {
  container.addEventListener('click', (event) => {
    if (!comparisonIsRendered) return;
    const member = event.target.closest('[data-move]');
    if (member === null || member.dataset.minorMove === 'true') {
      if (currentViewIsSplit() && container !== elements.diffOutput) {
        const turningSyncOn = !scrollSyncEnabled();
        setScrollSyncEnabled(turningSyncOn);
        if (turningSyncOn) {
          hoveredPointerY = event.clientY;
          followWithSynchronisedScroll(container, true);
        }
      }
      return;
    }
    if (currentViewIsSplit()) setScrollSyncEnabled(false);
    const position = member.dataset.move;
    if (currentViewIsSplit()) {
      const otherPane = container === elements.paneOld ? elements.paneNew : elements.paneOld;
      const counterpart = otherPane.querySelector('[data-move-role="block"][data-move="' + position + '"]')
        || otherPane.querySelector('[data-move="' + position + '"]');
      if (counterpart !== null) {
        scrollWithinContainer(otherPane, counterpart);
        flashElement(counterpart);
      }
    } else {
      const counterpart = Array.from(container.querySelectorAll('[data-move="' + position + '"]'))
        .find((other) => other !== member) || null;
      if (counterpart !== null && counterpart.offsetParent !== null) {
        scrollWithinContainer(container, counterpart);
        flashElement(counterpart);
      }
    }
    flashElement(member);
  });
}

const URL_STATE_FIELDS = [
  ['view', 'settingView'],
  ['scope', 'settingScope'],
  ['unchanged', 'settingUnchanged'],
  ['detail', 'settingDetail'],
];

function writeUrlState() {
  const parameters = new URLSearchParams();
  for (const [key, groupId] of URL_STATE_FIELDS) parameters.set(key, segmentedValue(groupId));
  parameters.set('sync', scrollSyncIsEnabled ? 'on' : 'off');
  parameters.set('min', sensitivityControl.value);
  try {
    window.history.replaceState(null, '', '#' + parameters.toString());
  } catch (error) {
    return;
  }
}

function applyUrlState() {
  const parameters = new URLSearchParams(window.location.hash.slice(1));
  for (const [key, groupId] of URL_STATE_FIELDS) {
    const value = parameters.get(key);
    if (value === null) continue;
    const group = document.getElementById(groupId);
    const segment = group === null ? null : group.querySelector('.segment[data-value="' + value + '"]');
    if (segment === null) continue;
    selectSegment(group, segment);
  }
  document.body.classList.toggle('split-view', segmentedValue('settingView') === 'split');
  scrollSyncIsEnabled = parameters.get('sync') !== 'off';
  refreshScrollSyncIndicator();
  const minimum = parameters.get('min');
  if (minimum !== null && Array.from(sensitivityControl.options).some((option) => option.value === minimum)) {
    sensitivityControl.value = minimum;
  }
  document.body.classList.toggle('dim-unchanged', segmentedValue('settingUnchanged') === 'dim');
}

applyUrlState();
showPickerState();

