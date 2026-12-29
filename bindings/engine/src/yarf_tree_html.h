// A tree as one HTML file that can be zoomed, folded and asked about its nodes, with the mouse or the keyboard. It needs neither a server nor the internet, and says so to the browser: nothing can be loaded.
#ifndef YARF_TREE_HTML_H
#define YARF_TREE_HTML_H

#include "yarf_tree_picture.h"

namespace yarf {

struct HtmlStyle {
  std::string title;                          // of the page
  std::string font_family = "Arial";          // letters, digits, spaces, commas, - and _ only
  // red, green and blue in 0, ..., 255
  int background[3] = {255, 255, 255}, lines[3] = {100, 100, 100}, text[3] = {0, 0, 0};
};
// The picture of tree_picture() with these options, in UTF-8. Of each node it also has the whole rule, the way from the root, its cost and the shares of the classes. All names and the texts of custom
// functions are escaped. Trees with more than MOST_ENDS nodes at the lower ends are folded at first, from the depth on where there are more. Throws std::invalid_argument if the style makes no sense
std::string tree_html(ForestModel& model, int t, const TreePictureOptions& options, const HtmlStyle& style);
constexpr int MOST_ENDS = 32;

// Text for HTML, between tags or in an attribute in quotes. Control characters, which HTML cannot have, become the replacement character
std::string escape_html(const std::string& text);
// A color of the engine (see TreePicture) as #rrggbb: blue for numbers, one color for each class from blue over green to yellow, all of them so light that black text can be read. "" for no shade
std::string hex_color(int color_class, int num_classes, double shade);

}  // namespace yarf

#endif
