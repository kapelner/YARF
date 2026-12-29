// A tree as one HTML file: see yarf_tree_html.h
#include "yarf_forest.h"

#include "yarf_math.h"
#include "yarf_tree_html.h"

#include <map>

namespace yarf {

namespace {

constexpr double HTML_LINE_HEIGHT = 1.2;  // as in tree_picture()

// a place in pixels, with two digits
std::string px(double value) { return number_text("%.2f", value); }

std::string rgb(const int (&color)[3]) {
  for (int part : color) {
    if (part < 0 || part > 255) {
      throw std::invalid_argument("a color must have three numbers between 0 and 255");
    }
  }
  return "rgb(" + std::to_string(color[0]) + "," + std::to_string(color[1]) + "," + std::to_string(color[2]) + ")";
}

std::string attribute(const char* name, const std::string& value) { return std::string(" ") + name + "=\"" + value + "\""; }

std::vector<std::string> split_lines(const std::string& text) {
  std::vector<std::string> lines(1);
  for (char c : text) {
    if (c == '\n') {
      lines.push_back("");
    } else {
      lines.back() += c;
    }
  }
  return lines;
}

// Lines of text around the height `middle`. where: attributes for the place along x
std::string svg_text(const std::string& text, const std::string& where, double middle, double font_size, const char* its_class) {
  std::string result;
  const std::vector<std::string> lines = split_lines(text);
  for (std::size_t k = 0; k < lines.size(); k++) {
    if (!lines[k].empty()) {
      const double y = middle + (static_cast<double>(k) - (static_cast<double>(lines.size()) - 1) / 2) * HTML_LINE_HEIGHT * font_size + 0.35 * font_size;
      result += "<text" + attribute("class", its_class) + where + attribute("y", px(y)) + ">" + escape_html(lines[k]) + "</text>";
    }
  }
  return result;
}

std::string rectangle(double left, double top, double right, double bottom, const std::string& more) {
  return "<rect" + attribute("x", px(left)) + attribute("y", px(top)) + attribute("width", px(right - left)) + attribute("height", px(bottom - top)) + more + "/>";
}

std::string exact(double value) { return number_text("%.10g", value); }

// What is true of the observations that go to one side of a split, with all names in full
std::string condition(const Node& node, bool right, const TrainingData& data) {
  if (node.custom_split != nullptr) {
    std::string names, values;
    for (int j : node.custom_split->features) {
      names += (names.empty() ? "" : ", ") + data.feature_names.at(static_cast<std::size_t>(j));
    }
    for (double value : node.custom_split->values) {
      values += (values.empty() ? "" : ", ") + exact(value);
    }
    return std::string(right ? "right" : "left") + " side of a custom split on " + names + (values.empty() ? "" : " with the numbers " + values);
  }
  const std::string& name = data.feature_names.at(static_cast<std::size_t>(node.split_attribute));
  if (node.split_on_missing) {
    return name + (right == node.send_missing_data_right ? " is missing" : " is not missing");
  }
  const std::string missing = right == node.send_missing_data_right ? ", or it is missing" : "";
  if (node.left_levels.empty()) {
    return name + (right ? " > " : " <= ") + exact(node.split_value) + missing;
  }
  const std::vector<std::string>& levels = data.levels[static_cast<std::size_t>(node.split_attribute)];
  std::string names;
  for (std::size_t level = 1; level <= levels.size(); level++) {
    if (node.left_levels.has(static_cast<double>(level)) != right) {
      names += (names.empty() ? "" : ", ") + levels[level - 1];
    }
  }
  return name + " is one of: " + names + missing;
}

std::string row_of_details(const std::string& name, const std::string& value) { return "<dt>" + escape_html(name) + "</dt><dd>" + escape_html(value) + "</dd>"; }

// the part of a node that is only shown when it is asked for
std::string details_of(const Node& node, double prediction, const Node& root, const TrainingData& data, const TreePictureOptions& options) {
  std::string result = row_of_details("Node", std::to_string(node.id) + (node.is_leaf ? ", a leaf" : "") + ", depth " + std::to_string(node.depth));
  if (node.parent != nullptr) {
    std::vector<std::string> way;
    for (const Node* at = &node; at->parent != nullptr; at = at->parent) {
      way.push_back("<li>" + escape_html(condition(*at->parent, at->parent->right == at, data)) + "</li>");
    }
    result += "<dt>Way from the root</dt><dd><ol>";
    for (std::size_t k = way.size(); k-- > 0;) {
      result += way[k];
    }
    result += "</ol></dd>";
  }
  if (!node.is_leaf) {
    result += row_of_details("Left", condition(node, false, data)) + row_of_details("Right", condition(node, true, data));
  }
  if (!is_missing(prediction)) {
    const bool is_class = !data.is_a_regression && prediction >= 1 && prediction <= static_cast<double>(options.class_names.size()) && prediction == std::floor(prediction);
    result += row_of_details(node.is_leaf ? "Prediction" : "Prediction if it were a leaf", is_class ? options.class_names[static_cast<std::size_t>(prediction) - 1] : exact(prediction));
  }
  result += row_of_details("Observations", std::to_string(node.nodeSize()) + " of " + std::to_string(root.nodeSize()) + " (" + number_text("%.1f", 100.0 * node.nodeSize() / root.nodeSize()) + "%)");
  if (std::isfinite(node.node_cost)) {
    result += row_of_details("Cost", exact(node.node_cost));
  }
  if (!data.is_a_regression) {
    const VectorXd ys = node.node_ys(), weights = node.weights();
    std::map<int, Sum> of_class;
    Sum total;
    for (int i = 0; i < ys.size(); i++) {
      of_class[static_cast<int>(ys[i])].add(weights[i]);
      total.add(weights[i]);
    }
    std::string shares;
    for (const auto& one : of_class) {
      if (total.value() > 0) {
        const std::string name = one.first >= 1 && one.first <= static_cast<int>(options.class_names.size()) ? options.class_names[static_cast<std::size_t>(one.first) - 1] : std::to_string(one.first);
        shares += "<li>" + escape_html(name + ": " + number_text("%.1f", 100 * one.second.value() / total.value()) + "%") + "</li>";
      }
    }
    result += "<dt>Shares of the classes" + std::string(node.tree->row_weights() == nullptr ? "" : ", with weights") + "</dt><dd><ul>" + shares + "</ul></dd>";
  }
  return result;
}

// Colors of hcl.colors(n, "viridis") in R, without the first quarter, which is too dark for text (Zeileis, Fisher, Hornik, Ihaka, McWhite, Murrell, Stauffer and Wilke 2020, colorspace: a toolbox for manipulating and
// assessing colors and palettes, https://doi.org/10.18637/jss.v096.i01)
constexpr int CLASS_COLORS[][3] = {{0x00, 0x58, 0x8B}, {0x00, 0x67, 0x91}, {0x00, 0x75, 0x95}, {0x00, 0x82, 0x98}, {0x00, 0x8F, 0x97}, {0x00, 0x9B, 0x95}, {0x00, 0xA7, 0x91}, {0x00, 0xB2, 0x8A},
                                   {0x00, 0xBB, 0x80}, {0x00, 0xC4, 0x75}, {0x53, 0xCC, 0x67}, {0x7E, 0xD3, 0x57}, {0xA2, 0xD9, 0x45}, {0xC2, 0xDE, 0x34}, {0xE1, 0xE2, 0x2B}, {0xFD, 0xE3, 0x33}};

const char* const STYLE = R"css(
*{box-sizing:border-box}
body{margin:0;height:100vh;display:flex;flex-direction:column}
#bar{display:flex;flex-wrap:wrap;gap:.4em;align-items:center;padding:.5em .8em;border-bottom:1px solid var(--lines)}
#bar h1{font-size:1.1em;margin:0 1em 0 0}
button{font:inherit;padding:.3em .8em;cursor:pointer}
#main{flex:1;display:flex;min-height:0}
#view{flex:1;overflow:auto;cursor:grab}
#view.dragged{cursor:grabbing;user-select:none}
#view svg{display:block}
#ask{width:20em;max-width:40%;overflow:auto;padding:.8em;border-left:1px solid var(--lines);overflow-wrap:anywhere}
#ask h2{font-size:1em;margin:0 0 .5em}
#ask dt{font-weight:bold;margin-top:.6em}
#ask dd{margin:0}
#ask ol,#ask ul{margin:0;padding-left:1.4em}
.node{cursor:pointer;outline:none}
.node .box{stroke:var(--lines);stroke-width:1}
.node.on .box{stroke:var(--text);stroke-width:3}
.node:focus .ring{stroke:#257de0;stroke-width:3;stroke-dasharray:6 3}
.ring{fill:none;stroke:none}
.link{fill:none;stroke:var(--lines);stroke-linecap:square}
.link.on{stroke:var(--text)}
.middle{text-anchor:middle}
.own{text-anchor:middle;font-weight:bold}
.point{fill:var(--text);fill-opacity:.45}
.mark0{stroke:var(--lines)}
.mark1{stroke:var(--text);stroke-width:1.5;stroke-dasharray:3 3}
.mark2{stroke:var(--text);stroke-width:2}
.bar{stroke:var(--lines);stroke-width:.5}
.fold{display:none}
.folded .fold{display:inline}
.fold rect{fill:var(--text)}
.fold text{fill:var(--back);text-anchor:middle}
.gone{display:none}
@media (max-width:700px){#main{flex-direction:column}#ask{width:auto;max-width:none;height:35%;border-left:0;border-top:1px solid var(--lines)}}
@media print{#bar button,#ask{display:none}#view{overflow:visible}}
)css";

// It only moves what is there: all texts are in the page already. The places after folding follow the rule of tree_picture(): lower ends at equal distances, and split nodes midway between their daughters.
const char* const SCRIPT = R"js(
(function () {
  'use strict';
  var view = document.getElementById('view'), svg = view.querySelector('svg'), ask = document.getElementById('details'), hint = document.getElementById('hint');
  var elements = Array.prototype.slice.call(svg.querySelectorAll('.node')), legend = document.getElementById('legend');
  var start = +svg.getAttribute('data-start'), step = +svg.getAttribute('data-step'), most = +svg.getAttribute('data-most'), zoom = 1, current = 0, width = 0, height = 0, full = +svg.getAttribute('data-height'), low = 0;
  var nodes = elements.map(function (element) {
    var daughters = element.getAttribute('data-daughters');
    var box = element.querySelector('.box'), half = +box.getAttribute('height') / 2;
    low = Math.max(low, +element.getAttribute('data-y') + half);
    return {element: element, link: null, half: half, side: +box.getAttribute('width') / 2, x0: +element.getAttribute('data-x'), y: +element.getAttribute('data-y'), parent: +element.getAttribute('data-parent'),
            depth: +element.getAttribute('aria-level'), daughters: daughters ? daughters.split(' ').map(Number) : [], folded: false, shown: true, x: 0};
  });
  Array.prototype.forEach.call(svg.querySelectorAll('.link'), function (link) { nodes[+link.getAttribute('data-to')].link = link; });

  function place() {
    var ends = 0, k, node;
    for (k = 0; k < nodes.length; k++) {
      node = nodes[k];
      node.shown = k === 0 || (nodes[node.parent].shown && !nodes[node.parent].folded);
      if (node.shown && (node.folded || node.daughters.length === 0)) { node.x = start + step * (ends + 0.5); ends++; }
    }
    for (k = nodes.length - 1; k >= 0; k--) {
      node = nodes[k];
      if (node.shown && !node.folded && node.daughters.length) { node.x = (nodes[node.daughters[0]].x + nodes[node.daughters[1]].x) / 2; }
    }
    nodes.forEach(function (one) {
      one.element.classList.toggle('gone', !one.shown);
      one.element.classList.toggle('folded', one.folded);
      if (one.daughters.length) { one.element.setAttribute('aria-expanded', String(!one.folded)); }
      one.element.setAttribute('transform', 'translate(' + (one.x - one.x0) + ' 0)');
      if (one.link) {
        one.link.classList.toggle('gone', !one.shown);
        if (one.shown) { one.link.setAttribute('d', 'M' + nodes[one.parent].x + ' ' + nodes[one.parent].y + 'H' + one.x + 'V' + one.y); }
      }
    });
    // the page is as large as what is shown, with the legend right below it
    var right = 0, down = 0;
    nodes.forEach(function (one) { if (one.shown) { right = Math.max(right, one.x + one.side); down = Math.max(down, one.y + one.half); } });
    legend.setAttribute('transform', 'translate(0 ' + (down - low) + ')');
    var below = legend.getBBox();
    width = Math.max(right + 20, below.x + below.width + 20);
    height = full + down - low;
    svg.setAttribute('viewBox', '0 0 ' + width + ' ' + height);
    resize();
  }
  function resize() {
    svg.setAttribute('width', width * zoom);
    svg.setAttribute('height', height * zoom);
  }
  function setZoom(value) {
    var middleX = (view.scrollLeft + view.clientWidth / 2) / zoom, middleY = (view.scrollTop + view.clientHeight / 2) / zoom;
    zoom = Math.min(8, Math.max(0.05, value));
    resize();
    view.scrollLeft = middleX * zoom - view.clientWidth / 2;
    view.scrollTop = middleY * zoom - view.clientHeight / 2;
  }
  function fit() {
    setZoom(Math.min(view.clientWidth / width, view.clientHeight / height, 1.5) * 0.99);
  }
  function tell(k) {
    var from = document.getElementById('about' + k);
    ask.textContent = '';
    Array.prototype.forEach.call(from.childNodes, function (child) { ask.appendChild(child.cloneNode(true)); });
    hint.hidden = true;
  }
  function select(k, move) {
    nodes[current].element.setAttribute('tabindex', '-1');
    nodes[current].element.setAttribute('aria-selected', 'false');
    current = k;
    nodes[k].element.setAttribute('tabindex', '0');
    nodes[k].element.setAttribute('aria-selected', 'true');
    tell(k);
    if (move) {
      nodes[k].element.focus({preventScroll: true});
      var box = nodes[k].element.getBoundingClientRect(), frame = view.getBoundingClientRect();
      if (box.left < frame.left || box.right > frame.right) { view.scrollLeft += (box.left + box.right - frame.left - frame.right) / 2; }
      if (box.top < frame.top || box.bottom > frame.bottom) { view.scrollTop += (box.top + box.bottom - frame.top - frame.bottom) / 2; }
    }
  }
  function fold(k) {
    if (nodes[k].daughters.length) { nodes[k].folded = !nodes[k].folded; place(); }
  }
  function foldAll(folded) {
    nodes.forEach(function (node, k) { node.folded = folded && k > 0 && node.daughters.length > 0; });
    place();
    while (!nodes[current].shown) { select(nodes[current].parent, false); }
    fit();
  }
  function beside(k, direction) {
    for (var other = k + direction; other >= 0 && other < nodes.length; other += direction) {
      if (nodes[other].shown && nodes[other].depth === nodes[k].depth) { return other; }
    }
    return k;
  }
  function act(name) {
    if (name === 'in') { setZoom(zoom * 1.25); }
    if (name === 'out') { setZoom(zoom / 1.25); }
    if (name === 'fit') { fit(); }
    if (name === 'fold') { foldAll(true); }
    if (name === 'unfold') { foldAll(false); }
  }
  elements.forEach(function (element, k) {
    element.addEventListener('focus', function () { if (k !== current || !hint.hidden) { select(k, false); } });
    element.addEventListener('click', function () { if (!moved) { select(k, true); } });
    element.addEventListener('dblclick', function () { fold(k); });
    element.querySelector('.fold').addEventListener('click', function () { fold(k); });
    element.addEventListener('keydown', function (event) {
      var node = nodes[k], to = null;
      if (event.ctrlKey || event.altKey || event.metaKey) { return; }
      if (event.key === 'ArrowUp') { to = k === 0 ? 0 : node.parent; }
      else if (event.key === 'ArrowDown') { to = node.daughters.length && !node.folded ? node.daughters[0] : k; }
      else if (event.key === 'ArrowLeft') { to = beside(k, -1); }
      else if (event.key === 'ArrowRight') { to = beside(k, 1); }
      else if (event.key === 'Home') { to = 0; }
      else if (event.key === 'Enter' || event.key === ' ') { fold(k); to = k; }
      if (to !== null) { event.preventDefault(); select(to, true); }
    });
  });
  document.addEventListener('keydown', function (event) {
    if (event.ctrlKey || event.altKey || event.metaKey) { return; }
    var name = {'+': 'in', '=': 'in', '-': 'out', '0': 'fit'}[event.key];
    if (name) { event.preventDefault(); act(name); }
  });
  document.getElementById('bar').addEventListener('click', function (event) {
    var name = event.target.getAttribute('data-act');
    if (name) { act(name); }
  });
  view.addEventListener('wheel', function (event) {
    if (event.ctrlKey) { event.preventDefault(); setZoom(zoom * (event.deltaY < 0 ? 1.1 : 1 / 1.1)); }
  }, {passive: false});
  var from = null, moved = false;
  view.addEventListener('mousedown', function (event) { from = [event.clientX, event.clientY, view.scrollLeft, view.scrollTop]; moved = false; });
  window.addEventListener('mousemove', function (event) {
    if (!from) { return; }
    if (Math.abs(event.clientX - from[0]) + Math.abs(event.clientY - from[1]) > 4) { moved = true; view.classList.add('dragged'); }
    if (moved) { view.scrollLeft = from[2] - event.clientX + from[0]; view.scrollTop = from[3] - event.clientY + from[1]; }
  });
  window.addEventListener('mouseup', function () { from = null; view.classList.remove('dragged'); });

  document.getElementById('bar').querySelectorAll('button').forEach(function (button) { button.hidden = false; });
  if (nodes.filter(function (node) { return node.daughters.length === 0; }).length > most) {
    var depth = 1;
    while (nodes.filter(function (node) { return node.depth === depth + 1 || (node.depth <= depth && node.daughters.length === 0); }).length <= most) { depth++; }
    nodes.forEach(function (node) { node.folded = node.depth >= depth && node.daughters.length > 0; });
  }
  place();
  select(0, false);
  fit();
})();
)js";

}  // namespace

std::string escape_html(const std::string& text) {
  std::string result;
  for (char c : text) {
    const unsigned char byte = static_cast<unsigned char>(c);
    if (c == '&') {
      result += "&amp;";
    } else if (c == '<') {
      result += "&lt;";
    } else if (c == '>') {
      result += "&gt;";
    } else if (c == '"') {
      result += "&quot;";
    } else if (c == '\'') {
      result += "&#39;";
    } else if ((byte < 32 && c != '\n' && c != '\t') || byte == 127) {
      result += "\xEF\xBF\xBD";
    } else {
      result += c;
    }
  }
  return result;
}

std::string hex_color(int color_class, int num_classes, double shade) {
  if (is_missing(shade)) {
    return "";
  }
  double full[3] = {0x25, 0x7D, 0xE0};
  if (color_class > 0) {
    const int last = static_cast<int>(sizeof(CLASS_COLORS) / sizeof(CLASS_COLORS[0])) - 1;
    const double place = num_classes > 1 ? static_cast<double>(last) * (std::min(color_class, num_classes) - 1) / (num_classes - 1) : 0;
    const int below = std::min(last - 1, static_cast<int>(place));
    for (int part = 0; part < 3; part++) {
      full[part] = CLASS_COLORS[below][part] + (place - below) * (CLASS_COLORS[below + 1][part] - CLASS_COLORS[below][part]);
    }
  }
  const double strength = color_class > 0 ? 0.1 + 0.6 * shade : 0.03 + 0.97 * shade;
  std::string result = "#";
  for (double part : full) {
    const int mixed = static_cast<int>(255 - (255 - part) * strength + 0.5);
    const char* const DIGITS = "0123456789abcdef";
    result += DIGITS[mixed / 16];
    result += DIGITS[mixed % 16];
  }
  return result;
}

std::string tree_html(ForestModel& model, int t, const TreePictureOptions& options, const HtmlStyle& style) {
  if (style.font_family.empty() || !std::all_of(style.font_family.begin(), style.font_family.end(), [](char c) {
        return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == ' ' || c == ',' || c == '-' || c == '_';
      })) {
    throw std::invalid_argument("the name of the font can only have letters, digits, spaces, commas, - and _");
  }
  const TreePicture p = tree_picture(model, t, options);
  const Tree& tree = model.tree(t);
  const TrainingData& data = model.data();
  const std::string back = rgb(style.background), lines = rgb(style.lines), text = rgb(style.text), title = escape_html(style.title);
  const std::size_t num = p.id.size();
  int num_classes = static_cast<int>(options.class_names.size());
  for (int k : p.color_class) {
    num_classes = std::max(num_classes, k);
  }

  // which rows of the picture the daughters of a node are. Their parents come first.
  std::vector<int> parent(num, -1);
  std::vector<std::vector<int>> daughters(num);
  std::map<int, int> row_of;  // of each node by its id
  for (std::size_t k = 0; k < num; k++) {
    row_of[p.id[k]] = static_cast<int>(k);
  }
  for (std::size_t line = 0; line < p.line_to.size(); line += 2) {
    const std::size_t to = static_cast<std::size_t>(p.line_to[line]);
    parent[to] = row_of.at(tree.nodes[static_cast<std::size_t>(p.id[to])]->parent->id);
    daughters[static_cast<std::size_t>(parent[to])].push_back(static_cast<int>(to));
  }
  double start = 0, step = 0;  // of the lower ends
  std::vector<double> ends;
  for (std::size_t k = 0; k < num; k++) {
    if (daughters[k].empty()) {
      ends.push_back(p.x[k]);
    }
  }
  step = ends.size() > 1 ? ends[1] - ends[0] : options.leaf_distance;
  start = ends[0] - step / 2;

  // the small plots, for each node
  std::vector<std::string> plots(num);
  for (std::size_t k = 0; k < p.panel_left.size(); k++) {
    plots[k] += rectangle(p.panel_left[k], p.panel_top[k], p.panel_right[k], p.panel_bottom[k], attribute("fill", back));
  }
  for (std::size_t b = 0; b < p.bar_node.size(); b++) {
    plots[static_cast<std::size_t>(p.bar_node[b])] +=
        rectangle(p.bar_left[b], p.bar_top[b], p.bar_right[b], p.bar_bottom[b], attribute("class", "bar") + attribute("fill", hex_color(p.bar_class[b], num_classes, 1)));
  }
  for (std::size_t i = 0; i < p.point_node.size(); i++) {
    plots[static_cast<std::size_t>(p.point_node[i])] += "<circle class=\"point\"" + attribute("cx", px(p.point_x[i])) + attribute("cy", px(p.point_y[i])) + " r=\"1.5\"/>";
  }
  for (std::size_t m = 0; m < p.mark_node.size(); m++) {
    plots[static_cast<std::size_t>(p.mark_node[m])] += "<line" + attribute("class", "mark" + std::to_string(p.mark_kind[m])) + attribute("x1", px(p.mark_from_x[m])) + attribute("y1", px(p.mark_from_y[m])) +
                                                       attribute("x2", px(p.mark_to_x[m])) + attribute("y2", px(p.mark_to_y[m])) + "/>";
  }

  std::string html = "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n"
                     "<meta http-equiv=\"Content-Security-Policy\" content=\"default-src 'none'; style-src 'unsafe-inline'; script-src 'unsafe-inline'\">\n"
                     "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n<title>" + title + "</title>\n<style>\n:root{--back:" + back + ";--lines:" + lines + ";--text:" + text +
                     "}\nbody{background:var(--back);color:var(--text);font-family:" + style.font_family + ",sans-serif;font-size:14px}\nsvg text{fill:var(--text);font-size:" + px(options.font_size) + "px}" + STYLE +
                     "</style>\n</head>\n<body>\n";
  html += "<div id=\"bar\"><h1>" + title + "</h1>"
          "<button type=\"button\" hidden data-act=\"in\" aria-label=\"Larger\">+</button><button type=\"button\" hidden data-act=\"out\" aria-label=\"Smaller\">&minus;</button>"
          "<button type=\"button\" hidden data-act=\"fit\">Fit</button><button type=\"button\" hidden data-act=\"fold\">Fold all</button><button type=\"button\" hidden data-act=\"unfold\">Unfold all</button></div>\n";
  html += "<div id=\"main\">\n<div id=\"view\">\n<svg xmlns=\"http://www.w3.org/2000/svg\" role=\"tree\"" + attribute("aria-label", title) + attribute("width", px(p.width)) + attribute("height", px(p.height)) +
          attribute("viewBox", "0 0 " + px(p.width) + " " + px(p.height)) + attribute("data-height", px(p.height)) + attribute("data-start", px(start)) +
          attribute("data-step", px(step)) + attribute("data-most", std::to_string(MOST_ENDS)) + ">\n";
  for (std::size_t line = 0; line < p.line_to.size(); line += 2) {  // the two lines of a node are one path
    const std::size_t to = static_cast<std::size_t>(p.line_to[line]);
    const bool on = p.line_on_path[line] == 1;
    html += "<path" + attribute("class", on ? "link on" : "link") + attribute("data-to", std::to_string(to)) +
            attribute("d", "M" + px(p.from_x[line]) + " " + px(p.from_y[line]) + "H" + px(p.to_x[line]) + "V" + px(p.to_y[line + 1])) +
            attribute("stroke-width", px(on ? std::max(3.0, p.line_width[line]) : p.line_width[line])) + "/>\n";
  }
  for (std::size_t k = 0; k < num; k++) {
    const std::string at = attribute("x", px(p.x[k])), color = hex_color(p.color_class[k], num_classes, p.shade[k]);
    std::string of_daughters;
    for (int daughter : daughters[k]) {
      of_daughters += (of_daughters.empty() ? "" : " ") + std::to_string(daughter);
    }
    std::string spoken = p.label[k] + (p.own_value[k].empty() ? "" : "\n" + p.own_value[k]) + (p.text[k].empty() ? "" : "\n" + p.text[k]);
    std::replace(spoken.begin(), spoken.end(), '\n', ' ');
    const int depth = tree.nodes[static_cast<std::size_t>(p.id[k])]->depth;
    html += "<g role=\"treeitem\"" + attribute("class", p.on_path[k] == 1 ? "node on" : "node") + attribute("tabindex", k == 0 ? "0" : "-1") + attribute("aria-level", std::to_string(depth)) +
            attribute("aria-label", escape_html(spoken)) + attribute("data-x", px(p.x[k])) + attribute("data-y", px(p.y[k])) + attribute("data-parent", std::to_string(parent[k])) +
            attribute("data-daughters", of_daughters) + ">";
    html += rectangle(p.left[k], p.top[k], p.right[k], p.bottom[k], attribute("class", "box") + attribute("fill", color.empty() ? back : color));
    html += svg_text(p.label[k], at, p.label_y[k], options.font_size, "middle") + svg_text(p.own_value[k], at, p.own_value_y[k], options.font_size, "own");
    const double text_height = static_cast<double>(split_lines(p.text[k]).size()) * HTML_LINE_HEIGHT * options.font_size;
    html += svg_text(p.text[k], attribute("x", px(p.text_x[k])), p.text_y[k] + text_height / 2, options.font_size, "free") + plots[k];
    html += rectangle(p.left[k] - 4, p.top[k] - 4, p.right[k] + 4, p.bottom[k] + 4, attribute("class", "ring"));
    // a sign below a folded node
    html += "<g class=\"fold\">" + rectangle(p.x[k] - 12, p.bottom[k] + 2, p.x[k] + 12, p.bottom[k] + 14, " rx=\"6\"") + "<text" + at + attribute("y", px(p.bottom[k] + 10)) + " style=\"font-size:10px\">+</text></g>";
    html += "</g>\n";
  }
  html += "<g id=\"legend\">";
  if (!p.note.empty()) {
    html += svg_text(p.note, attribute("x", px(p.note_x)), p.note_y, options.font_size, "free") + "\n";
  }
  if (!p.legend.title.empty()) {
    html += svg_text(p.legend.title, attribute("x", px(p.legend.title_x)), p.legend.title_y, options.font_size, "free") + "\n";
    const double half = p.legend.size / 2;
    for (std::size_t k = 0; k < p.legend.x.size(); k++) {
      html += rectangle(p.legend.x[k] - half, p.legend.y[k] - half, p.legend.x[k] + half, p.legend.y[k] + half,
                        attribute("class", "bar") + attribute("fill", hex_color(p.legend.color_class[k], num_classes, p.legend.shade[k]))) +
              svg_text(p.legend.label[k], attribute("x", px(p.legend.label_x[k])), p.legend.y[k], options.font_size, "free") + "\n";
    }
  }
  html += "</g></svg>\n</div>\n<aside id=\"ask\" aria-label=\"About the node\"><h2>About the node</h2>\n"
          "<p id=\"hint\">Click a node, or go through the tree with the arrow keys. Enter or a double click folds what is below a node. + and - change the size, and 0 fits the tree into the window.</p>\n"
          "<dl id=\"details\" aria-live=\"polite\"></dl></aside>\n</div>\n";
  for (std::size_t k = 0; k < num; k++) {
    const Node& node = *tree.nodes[static_cast<std::size_t>(p.id[k])];
    html += "<dl hidden" + attribute("id", "about" + std::to_string(k)) + ">" + details_of(node, p.prediction[k], *tree.root, data, options) +
            (!node.is_leaf && daughters[k].empty() ? row_of_details("Below", "There are more splits, which are not in this file because of the largest depth.") : "") + "</dl>\n";
  }
  html += "<script>" + std::string(SCRIPT) + "</script>\n</body>\n</html>\n";
  return html;
}

}  // namespace yarf
