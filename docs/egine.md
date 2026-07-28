自己做 EPUB 文本排版 engine，本质上是在做一个“小型浏览器排版内核”。不需要做到 WebKit 那么复杂，但至少要有：

```
EPUB XHTML
    |
    v
解析 DOM
    |
    v
样式计算 (CSS subset)
    |
    v
Layout Engine
    |
    +--> 字符测量
    |
    +--> 换行算法
    |
    +--> 行布局
    |
    +--> 分页
    |
    v
Renderer
    |
    v
Bogue Canvas / Image
```

对于 OCaml + Bogue，我建议这样设计。

---

## 1. 第一层：解析 EPUB

EPUB 实际上：

```
book.epub
 |
 +-- mimetype
 +-- META-INF/container.xml
 +-- content.opf
 +-- chapter1.xhtml
 +-- chapter2.xhtml
 +-- style.css
```

你需要：

* ZIP 解压
* XML parser
* HTML parser

OCaml 可以用：

* `zip`
* `xmlm`
* `markup`

得到：

```ocaml
type node =
  | Text of string
  | Element of {
      tag:string;
      attrs:(string*string) list;
      children:node list;
    }
```

例如：

HTML:

```html
<p>Hello <em>world</em></p>
```

变成：

```
Element(p)
 |
 + Text("Hello ")
 |
 + Element(em)
       |
       + Text("world")
```

---

## 2. CSS 简化

不用实现完整 CSS。

EPUB 常用：

```css
body {
    font-size: 18px;
    line-height: 1.5;
}

p {
    margin-bottom: 1em;
}

h1 {
    font-size: 2em;
}
```

定义：

```ocaml
type style = {
  font_size : float;
  font_weight : int;
  line_height : float;
  margin_top : float;
  margin_bottom : float;
}
```

然后 DOM 转成：

```
Styled tree
```

例如：

```
<p>
 Hello world
</p>


变成

Block {
 style={
   font_size=18;
 }
 children=[
   TextRun "Hello world"
 ]
}
```

---

## 3. 最核心：文字测量

这是 reflow 的关键。

你必须知道：

> 一个字符占多少 pixel

例如：

```
"Hello world"
```

字体：

```
DejaVu Sans 18px
```

测量：

```
H = 13px
e = 10px
l = 5px
...
```

得到：

```
Hello world
-----------
width = 105px
```

OCaml 里可以：

### 方案 A：SDL_ttf

Bogue 本身也是 SDL。

调用：

```
TTF_SizeUTF8()
```

得到：

```ocaml
measure :
 string ->
 font ->
 int
```

例如：

```ocaml
measure "hello" font
= 42
```

---

## 4. Line breaking（换行）

假设：

页面宽：

```
400px
```

文字：

```
This is a very long sentence
```

算法：

```
current_width=0

word="This"
width=35

35 < 400
加入


word="is"
width=12

47 <400
加入


...

word="sentence"
超过

换行
```

伪代码：

```ocaml
let wrap words max_width =
  let rec loop line result = function

  | [] ->
      line::result

  | w::rest ->

      let new_width =
        measure(line ^ " " ^ w)
      in

      if new_width < max_width then
        loop (line^" "^w) result rest

      else
        loop w (line::result) rest

  in
  loop "" [] words
```

---

## 5. 行布局

得到：

```
Line 1:
 x=20
 y=20
 "This is a very"

Line 2:
 x=20
 y=48
 "long sentence"
```

结构：

```ocaml
type glyph_line = {
 text:string;
 x:int;
 y:int;
 height:int;
}
```

---

## 6. Block layout

EPUB 不是只有文字：

还有：

```
<h1>
<p>
<img>
<blockquote>
<ul>
```

所以：

```ocaml
type layout =
 | Line of glyph_line list
 | Block of layout list
 | Image of image
```

例如：

```
chapter

Block
 |
 + Heading
 |
 + Paragraph
 |
 + Paragraph
 |
 + Image
```

---

## 7. Pagination（分页）

Kindle 那种翻页：

实际上只是：

```
layout height
        |
        v

viewport height

        |
        v

slice
```

例如：

屏幕：

```
800px
```

排版结果：

```
page height = 6000px


0-800       page1
800-1600    page2
1600-2400   page3
...
```

保存：

```ocaml
type page = {
 start_line:int;
 end_line:int;
}
```

---

## 8. 渲染到 Bogue

不要创建：

```
10000 Label
```

这会很慢。

推荐：

```
Bogue
 |
 + Canvas widget
        |
        + draw text
        + draw images
```

类似：

```ocaml
Canvas.draw_text
  ~x:20
  ~y:40
  "hello"
```

每页只画：

```
50~100 行
```

---

## 9. resize / 字体变化流程

这就是你现在缺的：

```
窗口变宽

      |
      v

new_width=900


      |
      v

layout_engine.layout
       (
        document,
        width=900,
        font_size=18
       )


      |
      v

pages重新生成


      |
      v

Canvas redraw
```

所以 reflow 是：

```
width
font
margin
line-height

        ↓

重新 layout
```

不是 resize widget。

---

## 10. 推荐开发顺序

不要一开始做完整 EPUB。

按这个顺序：

### Phase 1

纯文本：

```
string
 |
 wrap
 |
 draw
```

实现：

* UTF-8
* 字符测量
* 自动换行

### Phase 2

加入：

* paragraph
* heading
* margin

### Phase 3

加入：

* XHTML parser
* CSS

### Phase 4

加入：

* 图片
* table
* ruby（日文）
* footnote

---

如果目标是 **OCaml 写一个可用 EPUB reader**，最小可行版本大概：

```
Markup parser
      +
SDL_ttf measure
      +
自己写 line breaker
      +
Bogue Canvas renderer
```

几千行 OCaml 就能达到类似早期 Kindle 的效果。

真正困难的部分不是 Bogue，而是 **字体测量 + Unicode 分词 + line breaking**。这三个决定你的阅读体验。
