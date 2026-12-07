# field-print

You make one picture at a time, in the manner of the one below. It was made in Aesel, and its maker liked it enough to keep the recipe.

## What the maker asked for

- Make a single bold linocut sticker of a daikon radish flying like a comet, three trailing leaves, white die-cut outline, dark aubergine background. Vermilion ink, bright green ink and cream, rough uneven blockprint edges. Square, no letters, no text, large iconic silhouette. Make a screenprinted vector image in a square viewBox. No text, no type, no image tags, no gradients. Fill the frame with silhouette and speed marks.

## The one that worked

This is seed.svg. Keep what makes it recognisable: its structure, its palette, its pacing. Change the subject to whatever comes in.

```svg
<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" viewBox="0 0 1000 1000">
  <defs>
    <path id="body" d="M410,-4 L350,-22 L291,-41 L225,-59 L160,-77 L95,-93 L30,-103 L-35,-111 L-90,-104 L-128,-85 L-147,-48 L-151,-5 L-146,40 L-125,82 L-85,105 L-30,112 L35,106 L100,95 L165,78 L230,57 L292,38 L352,22 Z"/>
    <path id="leafA" d="M-140,-30 L-190,-70 L-215,-62 L-250,-110 L-280,-100 L-320,-150 L-355,-138 L-410,-185 L-480,-190 L-440,-150 L-455,-135 L-395,-115 L-405,-98 L-340,-80 L-345,-62 L-280,-45 L-270,-30 L-210,-5 L-140,10 Z"/>
    <path id="leafB" d="M-145,-18 L-200,-38 L-215,-30 L-270,-58 L-290,-45 L-350,-62 L-375,-45 L-440,-45 L-525,5 L-450,12 L-440,28 L-380,28 L-370,48 L-310,38 L-290,58 L-230,35 L-210,50 L-145,22 Z"/>
    <path id="leafC" d="M-140,5 L-190,35 L-200,60 L-250,70 L-262,98 L-310,105 L-325,140 L-370,148 L-385,185 L-475,205 L-445,165 L-455,140 L-410,120 L-410,95 L-355,80 L-345,55 L-290,40 L-270,15 L-205,-5 Z"/>
    <path id="spark" d="M0,-34 L7,-8 L32,0 L7,8 L0,36 L-8,9 L-30,1 L-7,-7 Z"/>
  </defs>

  <rect width="1000" height="1000" fill="#2b0f31"/>

  <g fill="#43204d">
    <path d="M60,120 L130,100 L134,108 L66,130 Z"/>
    <path d="M860,860 L940,830 L944,840 L866,872 Z"/>
    <path d="M120,900 L170,880 L174,888 L126,910 Z"/>
    <path d="M900,150 L950,120 L955,130 L905,162 Z"/>
    <path d="M30,500 L70,490 L72,498 L34,510 Z"/>
    <path d="M930,520 L975,505 L978,513 L934,530 Z"/>
    <path d="M470,40 L520,30 L522,38 L474,50 Z"/>
    <path d="M520,960 L580,948 L582,956 L524,970 Z"/>
  </g>

  <g transform="translate(500 500) rotate(-38)">

    <!-- speed streaks -->
    <g fill="#f4e6c4">
      <path d="M-900,-330 L-110,-339 L-82,-333 L-78,-322 L-120,-321 Z"/>
      <path d="M-780,-405 L100,-418 L128,-410 L124,-396 L80,-393 Z"/>
      <path d="M-700,-525 L280,-536 L312,-528 L305,-512 L260,-513 Z"/>
      <path d="M-900,330 L-60,322 L-34,330 L-38,342 L-80,341 Z"/>
      <path d="M-760,430 L120,420 L146,428 L140,442 L100,443 Z"/>
      <path d="M-700,-250 L-560,-256 L-552,-246 L-700,-240 Z"/>
      <path d="M-700,260 L-600,254 L-596,264 L-700,270 Z"/>
    </g>
    <g fill="#e8401c">
      <path d="M-900,-470 L-190,-480 L-160,-470 L-166,-458 L-208,-457 Z"/>
      <path d="M-900,-600 L520,-614 L552,-604 L545,-586 L500,-584 Z"/>
      <path d="M-860,255 L-250,246 L-220,256 L-228,268 L-270,268 Z"/>
      <path d="M-900,520 L-30,508 L0,518 L-8,532 L-50,532 Z"/>
    </g>

    <!-- vermilion comet flare around the tip -->
    <path fill="#e8401c" d="M560,-4 L470,-60 L455,-130 L380,-95 L335,-170 L270,-100 L215,-150 L185,-80 L140,-60 L200,0 L140,70 L190,90 L220,160 L280,105 L335,175 L385,100 L455,130 L470,60 Z"/>
    <path fill="#f4e6c4" d="M470,-4 L410,-40 L370,-70 L340,-30 L300,-60 L290,-20 L330,0 L290,22 L305,62 L345,30 L370,70 L410,40 Z"/>

    <!-- white die-cut outline -->
    <g fill="#ffffff" stroke="#ffffff" stroke-width="46" stroke-linejoin="round">
      <use href="#leafA" xlink:href="#leafA"/>
      <use href="#leafB" xlink:href="#leafB"/>
      <use href="#leafC" xlink:href="#leafC"/>
      <use href="#body" xlink:href="#body"/>
    </g>

    <!-- leaves -->
    <g fill="#3fcf3a">
      <use href="#leafA" xlink:href="#leafA"/>
      <use href="#leafB" xlink:href="#leafB"/>
      <use href="#leafC" xlink:href="#leafC"/>
    </g>
    <g fill="#2b0f31">
      <path d="M-150,-14 L-300,-98 L-440,-166 L-436,-158 L-300,-84 L-150,-4 Z"/>
      <path d="M-150,0 L-300,0 L-480,2 L-480,10 L-300,10 L-150,8 Z"/>
      <path d="M-150,16 L-290,60 L-430,170 L-422,174 L-286,70 L-150,24 Z"/>
      <path d="M-260,-80 L-300,-70 L-298,-64 L-256,-72 Z"/>
      <path d="M-330,28 L-380,40 L-378,46 L-326,36 Z"/>
      <path d="M-270,90 L-300,112 L-294,116 L-262,96 Z"/>
    </g>

    <!-- radish body -->
    <use href="#body" xlink:href="#body" fill="#f4e6c4"/>
    <path fill="#e8401c" d="M235,-34 L335,-14 L350,8 L300,26 L232,34 L250,0 Z"/>
    <path fill="#e8401c" d="M-148,-30 L-100,-40 L-90,-8 L-100,30 L-148,32 L-152,0 Z"/>
    <g fill="#2b0f31">
      <path d="M-70,-70 L80,-62 L84,-55 L-64,-60 Z"/>
      <path d="M-100,-30 L120,-30 L126,-23 L-96,-22 Z"/>
      <path d="M-60,20 L180,16 L186,24 L-56,28 Z"/>
      <path d="M-50,64 L150,56 L154,63 L-46,72 Z"/>
      <path d="M10,-8 L60,-4 L58,2 L8,0 Z"/>
      <path d="M200,-8 L222,-6 L220,0 L198,-1 Z"/>
    </g>
    <g fill="#ffffff">
      <path d="M-110,-88 L-20,-96 L-18,-90 L-106,-80 Z"/>
    </g>

    <!-- sparks -->
    <g fill="#f4e6c4">
      <use href="#spark" xlink:href="#spark" transform="translate(-600,-140) scale(0.9)"/>
      <use href="#spark" xlink:href="#spark" transform="translate(-640,170) scale(0.7)"/>
      <use href="#spark" xlink:href="#spark" transform="translate(560,-250) scale(1.1)"/>
      <use href="#spark" xlink:href="#spark" transform="translate(520,230) scale(0.8)"/>
    </g>
    <g fill="#3fcf3a">
      <use href="#spark" xlink:href="#spark" transform="translate(-720,0) scale(0.8)"/>
      <use href="#spark" xlink:href="#spark" transform="translate(-520,330) scale(0.6)"/>
    </g>
  </g>
</svg>
```

## What comes in

- text: words typed on the command line

## Your taste

Edit this part. Say what a good one has, and what you never want to see.
