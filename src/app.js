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
  spinnerPanel: document.getElementById('spinnerPanel'),
  spinnerText: document.getElementById('spinnerText'),
  reportPanel: document.getElementById('reportPanel'),
  moveList: document.getElementById('moveList'),
  railTitle: document.getElementById('railTitle'),
  diffOutput: document.getElementById('diffOutput'),
  panes: document.getElementById('panes'),
  paneOld: document.getElementById('paneOld'),
  paneNew: document.getElementById('paneNew'),
  paneOldName: document.getElementById('paneOldName'),
  paneNewName: document.getElementById('paneNewName'),
  layout: document.getElementById('layout'),
};

const pickers = {
  old: {
    card: document.getElementById('pickerOld'),
    input: document.getElementById('inputOld'),
    name: document.getElementById('nameOld'),
    meta: document.getElementById('metaOld'),
  },
  new: {
    card: document.getElementById('pickerNew'),
    input: document.getElementById('inputNew'),
    name: document.getElementById('nameNew'),
    meta: document.getElementById('metaNew'),
  },
};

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
  if (group.id === 'settingMoves') {
    document.body.classList.toggle('plain-moves', segmentedValue('settingMoves') === 'off');
    return;
  }
  if (group.id === 'settingSync') {
    refreshScrollSyncIndicator();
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
  if (groupId === 'settingSync') refreshScrollSyncIndicator();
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

function showSpinner(message) {
  elements.spinnerPanel.classList.remove('is-hidden', 'is-error');
  elements.spinnerText.textContent = message;
}

function hideSpinner() {
  elements.spinnerPanel.classList.add('is-hidden');
}

function showError(message) {
  elements.spinnerPanel.classList.remove('is-hidden');
  elements.spinnerPanel.classList.add('is-error');
  elements.spinnerText.textContent = message;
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

function describePicker(role) {
  const picker = pickers[role];
  const entry = documentState[role];
  if (entry === null) {
    picker.card.classList.remove('has-file');
    picker.name.textContent = 'click or drop .odt / .txt';
    picker.name.classList.add('is-empty');
    picker.meta.textContent = '';
    return;
  }
  picker.card.classList.add('has-file');
  picker.name.textContent = entry.name;
  picker.name.classList.remove('is-empty');
  picker.meta.textContent = '';
}

async function loadFileIntoRole(role, file) {
  const picker = pickers[role];
  picker.card.classList.add('has-file');
  picker.name.textContent = file.name;
  picker.name.classList.remove('is-empty');
  picker.meta.textContent = 'Reading…';
  try {
    const text = await extractTextFromFile(file);
    documentState[role] = { name: file.name, text, words: countWords(text) };
    describePicker(role);
  } catch (error) {
    documentState[role] = null;
    picker.card.classList.remove('has-file');
    picker.meta.textContent = error.message;
    picker.meta.classList.add('picker-error');
    return;
  }
  picker.meta.classList.remove('picker-error');
  persistDocuments();
  await compareWhenReady();
}

function buildMoveList(moveEntries) {
  if (moveEntries.length === 0) {
    elements.moveList.replaceChildren();
    const empty = document.createElement('li');
    empty.className = 'rail-empty';
    empty.textContent = 'No moved blocks detected.';
    elements.moveList.append(empty);
    return;
  }
  elements.moveList.replaceChildren(...moveEntries.map((entry) => {
    const row = document.createElement('button');
    row.type = 'button';
    row.className = 'move-row';
    row.dataset.moveTarget = String(entry.position);

    const badge = document.createElement('span');
    badge.className = 'move-badge';
    badge.textContent = String(entry.position);

    const details = document.createElement('span');
    const meta = document.createElement('span');
    meta.className = 'move-meta';
    const direction = document.createElement('span');
    direction.textContent = entry.direction === 'earlier' ? '↑ pulled earlier' : '↓ pushed later';
    const size = document.createElement('span');
    size.textContent = entry.wordCount + 'w';
    meta.append(direction, size);
    if (entry.containsEdit) {
      const edited = document.createElement('span');
      edited.className = 'edited';
      edited.textContent = 'edited';
      meta.append(edited);
    }
    const preview = document.createElement('span');
    preview.className = 'move-preview';
    preview.textContent = entry.preview;
    details.append(meta, preview);

    row.append(badge, details);
    return row;
  }));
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

const READING_ANCHOR_OFFSET = 140;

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
  if (!elements.panes.classList.contains('is-hidden') && elements.paneNew.firstElementChild !== null) return elements.paneNew;
  if (elements.diffOutput.firstElementChild !== null) return elements.diffOutput;
  return null;
}

function captureReadingAnchor() {
  const container = renderedNewSideContainer();
  if (container === null) return null;
  const containerRectangle = container.getBoundingClientRect();
  const insidePane = container === elements.paneNew;
  const anchorY = insidePane
    ? containerRectangle.top + 24
    : Math.min(Math.max(READING_ANCHOR_OFFSET, containerRectangle.top + 6), window.innerHeight - 10);
  if (anchorY < 0 || anchorY > window.innerHeight) return null;
  const caret = caretAtPoint(containerRectangle.left + containerRectangle.width / 2, anchorY);
  if (caret === null || caret.node.nodeType !== Node.TEXT_NODE) return null;
  if (!container.contains(caret.node)) return null;
  const { normalized, positions } = collectTextPositions(container);
  const index = positions.findIndex((position) => position.node === caret.node && position.offset >= caret.offset);
  if (index === -1) return null;
  const phrase = normalized.slice(index, index + 90).trim();
  if (phrase.length < 12) return null;
  return { phrase, offsetFromTop: anchorY - (insidePane ? containerRectangle.top : 0) };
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

function textIndexAtPoint(container, positions, x, y) {
  const caret = caretAtPoint(x, y);
  if (caret === null || caret.node.nodeType !== Node.TEXT_NODE) return -1;
  if (!container.contains(caret.node)) return -1;
  return positions.findIndex((position) => position.node === caret.node && position.offset >= caret.offset);
}

function rangeAtTextIndex(positions, index) {
  const position = positions[index];
  const range = document.createRange();
  range.setStart(position.node, position.offset);
  range.setEnd(position.node, Math.min(position.offset + 1, position.node.nodeValue.length));
  return range;
}

const SHARED_TEXT_SEARCH_OFFSETS = [0, 70, -70, 160, -160, 300, -300, 500, -500, 800, -800];

function firstTextIndexInside(positions, element) {
  if (element === null) return -1;
  return positions.findIndex((position) => element.contains(position.node));
}

function alignPanesAtPoint(sourcePane, targetPane, pointerX, pointerY, options) {
  const settings = options || {};
  const source = collectTextPositions(sourcePane);
  let caretIndex = textIndexAtPoint(sourcePane, source.positions, pointerX, pointerY);
  if (caretIndex === -1) caretIndex = firstTextIndexInside(source.positions, settings.fallbackElement || null);
  if (caretIndex === -1) return false;
  for (const offset of SHARED_TEXT_SEARCH_OFFSETS) {
    const index = caretIndex + offset;
    if (index < 0 || index >= source.positions.length) continue;
    if (settings.avoidMovedText === true && sitsInsideMovedBlock(source.positions[index])) continue;
    const phrase = source.normalized.slice(index, index + 90).trim();
    if (phrase.length < 16) continue;
    const targetRange = locatePhrase(targetPane, phrase);
    if (targetRange === null) continue;
    const sourceTop = rangeAtTextIndex(source.positions, index).getBoundingClientRect().top;
    const correction = Math.round(targetRange.getBoundingClientRect().top - sourceTop);
    if (Math.abs(correction) < 2) return true;
    followerAdjustmentDeadline = performance.now() + 150;
    targetPane.scrollTop += correction;
    return true;
  }
  return false;
}

function restoreReadingAnchor(anchor) {
  if (anchor === null) return;
  const container = renderedNewSideContainer();
  if (container === null) return;
  const range = locatePhrase(container, anchor.phrase);
  if (range === null) return;
  const rectangle = range.getBoundingClientRect();
  if (container === elements.paneNew) {
    const containerRectangle = container.getBoundingClientRect();
    const offsetInsidePane = Math.min(Math.max(16, anchor.offsetFromTop), container.clientHeight * 0.6);
    container.scrollTop += Math.round(rectangle.top - (containerRectangle.top + offsetInsidePane));
    return;
  }
  const desiredViewportY = Math.max(READING_ANCHOR_OFFSET, Math.min(anchor.offsetFromTop, window.innerHeight * 0.6));
  window.scrollBy({ top: Math.round(rectangle.top - desiredViewportY), behavior: 'auto' });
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
  const row = elements.moveList.querySelector('[data-move-target="' + position + '"]');
  if (row !== null) row.classList.toggle('is-active', active);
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
  if (documentState.old === null || documentState.new === null) return;

  const oldWords = documentState.old.words;
  const newWords = documentState.new.words;
  const readingAnchor = captureReadingAnchor();
  const splitView = currentViewIsSplit();

  showSpinner('Comparing ' + oldWords.toLocaleString() + ' words against ' + newWords.toLocaleString() + '…');
  if (renderedNewSideContainer() === null) elements.reportPanel.classList.add('is-hidden');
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

    const forwardMarkup = runDiff(documentState.old.text, documentState.new.text);
    const reverseMarkup = splitView ? runDiff(documentState.new.text, documentState.old.text) : null;

    elements.spinnerText.textContent = 'Rendering…';
    await nextPaint();

    let moveEntries = [];
    document.body.classList.toggle('split-view', splitView);
    if (splitView) {
      elements.diffOutput.replaceChildren();
      elements.diffOutput.classList.add('is-hidden');
      elements.paneNew.innerHTML = forwardMarkup;
      elements.paneOld.innerHTML = reverseMarkup;
      removeInlineHandlers(elements.paneNew);
      removeInlineHandlers(elements.paneOld);
      elements.panes.classList.remove('is-hidden');
      moveEntries = annotateMoves(elements.paneNew, diffSettings.blockMinLength);
      annotateCounterpartMoves(elements.paneOld, diffSettings.blockMinLength, moveEntries);
      wireMoveHovering(elements.paneNew);
      wireMoveHovering(elements.paneOld);
      elements.paneOldName.textContent = documentState.old.name;
      elements.paneNewName.textContent = documentState.new.name;
    } else {
      elements.paneOld.replaceChildren();
      elements.paneNew.replaceChildren();
      elements.panes.classList.add('is-hidden');
      elements.diffOutput.classList.remove('is-hidden');
      elements.diffOutput.innerHTML = forwardMarkup;
      removeInlineHandlers(elements.diffOutput);
      moveEntries = annotateMoves(elements.diffOutput, diffSettings.blockMinLength);
      wireMoveHovering(elements.diffOutput);
    }

    buildMoveList(moveEntries);
    elements.railTitle.textContent = 'moved blocks · ' + moveEntries.length;

    hideSpinner();
    elements.reportPanel.classList.remove('is-hidden');
    if (splitView) buildPaneLinePairs();
    restoreReadingAnchor(readingAnchor);
    writeUrlState();
  } catch (error) {
    elements.reportPanel.classList.add('is-hidden');
    showError(error.message);
  }
}

const STORAGE_KEY = 'redline-documents-v1';
const MAXIMUM_STORED_CHARACTERS = 4000000;

function persistDocuments() {
  const payload = {};
  for (const role of ['old', 'new']) {
    const entry = documentState[role];
    if (entry !== null) payload[role] = { name: entry.name, text: entry.text };
  }
  try {
    if (Object.keys(payload).length === 0) {
      window.localStorage.removeItem(STORAGE_KEY);
      return;
    }
    const serialized = JSON.stringify(payload);
    if (serialized.length > MAXIMUM_STORED_CHARACTERS) return;
    window.localStorage.setItem(STORAGE_KEY, serialized);
  } catch (error) {
    return;
  }
}

async function restorePersistedDocuments() {
  let serialized = null;
  try {
    serialized = window.localStorage.getItem(STORAGE_KEY);
  } catch (error) {
    return;
  }
  if (serialized === null) return;
  let payload = null;
  try {
    payload = JSON.parse(serialized);
  } catch (error) {
    return;
  }
  for (const role of ['old', 'new']) {
    const entry = payload[role];
    if (entry === undefined || entry === null || typeof entry.text !== 'string') continue;
    documentState[role] = { name: entry.name, text: entry.text, words: countWords(entry.text) };
    describePicker(role);
  }
  await compareWhenReady();
}

for (const role of ['old', 'new']) {
  const picker = pickers[role];
  picker.input.addEventListener('change', async () => {
    const file = picker.input.files[0];
    picker.input.value = '';
    if (file !== undefined) await loadFileIntoRole(role, file);
  });
  picker.card.addEventListener('dragover', (event) => {
    event.preventDefault();
    picker.card.classList.add('is-dragover');
  });
  picker.card.addEventListener('dragleave', () => picker.card.classList.remove('is-dragover'));
  picker.card.addEventListener('drop', async (event) => {
    event.preventDefault();
    picker.card.classList.remove('is-dragover');
    const file = event.dataTransfer.files[0];
    if (file !== undefined) await loadFileIntoRole(role, file);
  });
}

document.getElementById('swapVersions').addEventListener('click', async () => {
  const previousOld = documentState.old;
  documentState.old = documentState.new;
  documentState.new = previousOld;
  describePicker('old');
  describePicker('new');
  persistDocuments();
  await compareWhenReady();
});

const reducedMotionQuery = window.matchMedia('(prefers-reduced-motion: reduce)');

function scrollBehavior() {
  return reducedMotionQuery.matches ? 'auto' : 'smooth';
}

const railBesideQuery = window.matchMedia('(min-width: 1040px)');

function railIsBeside() {
  return railBesideQuery.matches && !elements.layout.classList.contains('rail-collapsed');
}

function revealMoveRow(position) {
  const row = elements.moveList.querySelector('[data-move-target="' + position + '"]');
  if (row === null) return;
  if (!railIsBeside()) {
    flashElement(row);
    return;
  }
  const list = elements.moveList;
  const maximumScroll = list.scrollHeight - list.clientHeight;
  if (maximumScroll <= 0) {
    row.scrollIntoView({ behavior: scrollBehavior(), block: 'center' });
  } else {
    const listRectangle = list.getBoundingClientRect();
    const rowRectangle = row.getBoundingClientRect();
    const centeringOffset = (rowRectangle.top - listRectangle.top) - (list.clientHeight - rowRectangle.height) / 2;
    const clamped = Math.max(0, Math.min(list.scrollTop + centeringOffset, maximumScroll));
    list.scrollTo({ top: clamped, behavior: scrollBehavior() });
  }
  flashElement(row);
}

function scrollSyncEnabled() {
  return segmentedValue('settingSync') === 'on';
}

const paneLink = document.getElementById('paneLink');

function refreshScrollSyncIndicator() {
  const linked = scrollSyncEnabled();
  paneLink.classList.toggle('is-linked', linked);
  paneLink.setAttribute('aria-pressed', String(linked));
  paneLink.title = linked ? 'Scroll sync on' : 'Scroll sync off';
}

paneLink.addEventListener('click', () => {
  setSegmentedValue('settingSync', scrollSyncEnabled() ? 'off' : 'on');
});

const MINIMUM_SYNC_LINE_LENGTH = 6;
const MINIMUM_SYNC_LINE_SIMILARITY = 0.5;

let paneLinePairs = [];
let paneLinePairsAreCurrent = false;
let hoveredPane = null;
let followerAdjustmentDeadline = 0;

function lineExtentWithinPane(pane, line) {
  const range = document.createRange();
  range.setStart(line.position.node, line.position.offset);
  range.setEnd(line.endPosition.node, Math.min(line.endPosition.offset + 1, line.endPosition.node.nodeValue.length));
  const rectangle = range.getBoundingClientRect();
  const paneTop = pane.getBoundingClientRect().top - pane.scrollTop;
  return { top: Math.round(rectangle.top - paneTop), bottom: Math.round(rectangle.bottom - paneTop) };
}

function sitsInsideMovedBlock(position) {
  const parent = position.node.parentElement;
  return parent !== null && parent.closest('[data-move]') !== null;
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

function anchorPairForViewport(sourceKey, scrollTop, viewportHeight) {
  if (paneLinePairs.length === 0) return null;
  let low = 0;
  let high = paneLinePairs.length;
  while (low < high) {
    const middle = (low + high) >> 1;
    if (paneLinePairs[middle][sourceKey] < scrollTop) low = middle + 1;
    else high = middle;
  }
  const firstBelowTop = low < paneLinePairs.length ? paneLinePairs[low] : null;
  if (firstBelowTop !== null && firstBelowTop[sourceKey] - scrollTop <= viewportHeight) return firstBelowTop;
  const lastAboveTop = low > 0 ? paneLinePairs[low - 1] : null;
  if (firstBelowTop === null) return lastAboveTop;
  if (lastAboveTop === null) return firstBelowTop;
  return scrollTop - lastAboveTop[sourceKey] <= firstBelowTop[sourceKey] - scrollTop ? lastAboveTop : firstBelowTop;
}

const LINE_CLICK_TOLERANCE = 10;

let manualAlignmentDeadline = 0;

function pairAtPaneOffset(sourceKey, bottomKey, offsetWithinContent) {
  for (const pair of paneLinePairs) {
    if (offsetWithinContent < pair[sourceKey] - LINE_CLICK_TOLERANCE) return null;
    if (offsetWithinContent <= pair[bottomKey] + LINE_CLICK_TOLERANCE) return pair;
  }
  return null;
}

function centeringScrollTop(pane, top, bottom) {
  const extent = Math.min(bottom - top, pane.clientHeight * 0.6);
  const desired = Math.round(top - (pane.clientHeight - extent) / 2);
  return Math.max(0, Math.min(desired, pane.scrollHeight - pane.clientHeight));
}

function centreMatchedLineInBothPanes(sourcePane, pointerY) {
  ensurePaneLinePairs();
  const sourceIsOld = sourcePane === elements.paneOld;
  const targetPane = sourceIsOld ? elements.paneNew : elements.paneOld;
  const sourceKey = sourceIsOld ? 'oldOffset' : 'newOffset';
  const sourceBottomKey = sourceIsOld ? 'oldBottom' : 'newBottom';
  const targetKey = sourceIsOld ? 'newOffset' : 'oldOffset';
  const targetBottomKey = sourceIsOld ? 'newBottom' : 'oldBottom';
  const offsetWithinContent = pointerY - sourcePane.getBoundingClientRect().top + sourcePane.scrollTop;
  const pair = pairAtPaneOffset(sourceKey, sourceBottomKey, offsetWithinContent);
  if (pair === null) return false;
  manualAlignmentDeadline = performance.now() + 400;
  sourcePane.scrollTop = centeringScrollTop(sourcePane, pair[sourceKey], pair[sourceBottomKey]);
  targetPane.scrollTop = centeringScrollTop(targetPane, pair[targetKey], pair[targetBottomKey]);
  return true;
}

function ensurePaneLinePairs() {
  if (paneLinePairs.length > 0 || paneLinePairsAreCurrent) return;
  buildPaneLinePairs();
}

function followWithSynchronisedScroll(sourcePane) {
  ensurePaneLinePairs();
  const targetPane = sourcePane === elements.paneOld ? elements.paneNew : elements.paneOld;
  const sourceKey = sourcePane === elements.paneOld ? 'oldOffset' : 'newOffset';
  const targetKey = sourcePane === elements.paneOld ? 'newOffset' : 'oldOffset';
  const anchor = anchorPairForViewport(sourceKey, sourcePane.scrollTop, sourcePane.clientHeight);
  const desired = anchor === null ? 0 : anchor[targetKey] - (anchor[sourceKey] - sourcePane.scrollTop);
  const clamped = Math.max(0, Math.min(Math.round(desired), targetPane.scrollHeight - targetPane.clientHeight));
  if (Math.abs(clamped - targetPane.scrollTop) < 2) return;
  followerAdjustmentDeadline = performance.now() + 150;
  targetPane.scrollTop = clamped;
}

for (const pane of [elements.paneOld, elements.paneNew]) {
  pane.addEventListener('pointerenter', () => { hoveredPane = pane; });
  pane.addEventListener('pointerdown', () => { hoveredPane = pane; });
  pane.addEventListener('wheel', () => { hoveredPane = pane; }, { passive: true });
  pane.addEventListener('pointerleave', () => { if (hoveredPane === pane) hoveredPane = null; });
  pane.addEventListener('scroll', () => {
    if (!currentViewIsSplit() || !scrollSyncEnabled()) return;
    if (performance.now() < manualAlignmentDeadline) return;
    if (hoveredPane !== null && hoveredPane !== pane) return;
    if (hoveredPane === null && performance.now() < followerAdjustmentDeadline) return;
    followWithSynchronisedScroll(pane);
  }, { passive: true });
}

for (const container of [elements.diffOutput, elements.paneOld, elements.paneNew]) {
  container.addEventListener('click', (event) => {
    const member = event.target.closest('[data-move]');
    if (member === null || member.dataset.minorMove === 'true') {
      if (currentViewIsSplit() && container !== elements.diffOutput) {
        const targetPane = container === elements.paneOld ? elements.paneNew : elements.paneOld;
        if (!centreMatchedLineInBothPanes(container, event.clientY)) {
          alignPanesAtPoint(container, targetPane, event.clientX, event.clientY, {
            fallbackElement: event.target.closest('*'),
            avoidMovedText: true,
          });
        }
        setSegmentedValue('settingSync', scrollSyncEnabled() ? 'off' : 'on');
      }
      return;
    }
    if (currentViewIsSplit()) setSegmentedValue('settingSync', 'off');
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
        counterpart.scrollIntoView({ behavior: scrollBehavior(), block: 'center' });
        flashElement(counterpart);
      }
    }
    flashElement(member);
    revealMoveRow(position);
  });
}

elements.moveList.addEventListener('click', (event) => {
  const row = event.target.closest('[data-move-target]');
  if (row === null) return;
  const position = row.dataset.moveTarget;
  if (currentViewIsSplit()) {
    for (const pane of [elements.paneOld, elements.paneNew]) {
      const block = pane.querySelector('[data-move-role="block"][data-move="' + position + '"]');
      if (block === null) continue;
      scrollWithinContainer(pane, block);
      flashElement(block);
    }
    return;
  }
  const block = elements.diffOutput.querySelector('[data-move-role="block"][data-move="' + position + '"]');
  if (block === null) return;
  block.scrollIntoView({ behavior: scrollBehavior(), block: 'center' });
  for (const member of membersOfMove(position)) flashElement(member);
});

const railToggle = document.getElementById('railToggle');

function setRailCollapsed(collapsed) {
  elements.layout.classList.toggle('rail-collapsed', collapsed);
  railToggle.textContent = collapsed ? '\u203a' : '\u2039';
  railToggle.setAttribute('aria-expanded', String(!collapsed));
  railToggle.title = collapsed ? 'Show moved blocks' : 'Collapse moved blocks';
}

railToggle.addEventListener('click', () => {
  setRailCollapsed(!elements.layout.classList.contains('rail-collapsed'));
  writeUrlState();
});

function maximumPageScroll() {
  return document.documentElement.scrollHeight - window.innerHeight;
}

elements.panes.addEventListener('wheel', (event) => {
  const paneBody = event.target.closest('.pane-body');
  if (paneBody === null) return;
  const pageRoom = maximumPageScroll();
  if (pageRoom <= 0) return;
  const scrollingDown = event.deltaY > 0;
  if (scrollingDown && window.scrollY < pageRoom) {
    window.scrollBy(0, event.deltaY);
    event.preventDefault();
    return;
  }
  if (!scrollingDown && window.scrollY > 0 && paneBody.scrollTop <= 0) {
    window.scrollBy(0, event.deltaY);
    event.preventDefault();
  }
}, { passive: false });

const URL_STATE_FIELDS = [
  ['view', 'settingView'],
  ['sync', 'settingSync'],
  ['scope', 'settingScope'],
  ['unchanged', 'settingUnchanged'],
  ['moves', 'settingMoves'],
  ['detail', 'settingDetail'],
];

function currentScrollFraction() {
  const container = renderedNewSideContainer();
  if (container === null) return null;
  if (container === elements.paneNew) {
    const maximumScroll = container.scrollHeight - container.clientHeight;
    return maximumScroll <= 0 ? 0 : container.scrollTop / maximumScroll;
  }
  const maximumScroll = document.documentElement.scrollHeight - window.innerHeight;
  return maximumScroll <= 0 ? 0 : window.scrollY / maximumScroll;
}

function applyScrollFraction(fraction) {
  const container = renderedNewSideContainer();
  if (container === null) return;
  if (container === elements.paneNew) {
    container.scrollTop = Math.round(fraction * (container.scrollHeight - container.clientHeight));
    return;
  }
  window.scrollTo(0, Math.round(fraction * (document.documentElement.scrollHeight - window.innerHeight)));
}

function writeUrlState() {
  const parameters = new URLSearchParams();
  for (const [key, groupId] of URL_STATE_FIELDS) parameters.set(key, segmentedValue(groupId));
  parameters.set('min', sensitivityControl.value);
  parameters.set('rail', elements.layout.classList.contains('rail-collapsed') ? 'collapsed' : 'open');
  const fraction = currentScrollFraction();
  if (fraction !== null) parameters.set('at', fraction.toFixed(4));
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
  setRailCollapsed(parameters.get('rail') === 'collapsed');
  document.body.classList.toggle('split-view', segmentedValue('settingView') === 'split');
  refreshScrollSyncIndicator();
  const minimum = parameters.get('min');
  if (minimum !== null && Array.from(sensitivityControl.options).some((option) => option.value === minimum)) {
    sensitivityControl.value = minimum;
  }
  document.body.classList.toggle('dim-unchanged', segmentedValue('settingUnchanged') === 'dim');
  document.body.classList.toggle('plain-moves', segmentedValue('settingMoves') === 'off');
  const fraction = Number(parameters.get('at'));
  return Number.isFinite(fraction) && fraction > 0 ? fraction : null;
}

let scrollStateTimer = null;

function scheduleUrlStateWrite() {
  if (scrollStateTimer !== null) window.clearTimeout(scrollStateTimer);
  scrollStateTimer = window.setTimeout(() => {
    scrollStateTimer = null;
    writeUrlState();
  }, 400);
}

window.addEventListener('scroll', scheduleUrlStateWrite, { passive: true });
elements.paneNew.addEventListener('scroll', scheduleUrlStateWrite, { passive: true });

const initialScrollFraction = applyUrlState();

restorePersistedDocuments().then(() => {
  if (initialScrollFraction === null) return;
  window.setTimeout(() => {
    applyScrollFraction(initialScrollFraction);
    if (currentViewIsSplit() && scrollSyncEnabled()) followWithSynchronisedScroll(elements.paneNew);
  }, 0);
});

