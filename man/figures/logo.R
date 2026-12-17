# This script draws man/figures/logo.png and a larger copy for slides and print,
# man/figures/logo-large.png; run from the package root. It also updates the
# Shiny app's copy of logo.png. The name is drawn as outlines, so no font is
# needed.
#
# A young pig trots across a meadow, nose first. Pigs sniff out truffles, and
# the truffle is already there: it is the package name, buried in the dirt below
# the pig's feet. Students do the same with the package: they search messy data
# for a known effect. This is a vector redrawing of logo_orig.png.

meadow <- "#4c5c28"
border <- "#2d370f"
dirt <- "#472502"
skin <- "#d28447"

pts <- function(x, y) paste(sprintf("%.1f,%.1f", x, y), collapse = " ")
hexs <- pts(
  c(260, 511.1, 511.1, 260, 8.9, 8.9),
  c(10, 155, 445, 590, 445, 155)
)

# Filled shapes have no outline of their own, and lines have no fill. That way,
# an outline can stay open where one part of the pig runs into another.
fill <- function(d, col = skin) {
  sprintf('<path d="%s" fill="%s" stroke="none"/>', d, col)
}
line <- function(d) sprintf('<path d="%s"/>', d)

# The two legs on the far side, behind the body. All four feet end in the same
# solid dark hoof.
far_legs <- c(
  fill("M395,465 L440,531 H469 L444,482 L464,464 L430,445 Z"),
  fill("M431,519 L453,507 L469,531 H440 Z", dirt),
  line("M393,469 L440,531 H469 L444,482 L464,465"),
  fill("M608,411 L679,498 L663,511 L573,450 L585,405 Z"),
  fill("M635,492 L655,469 L679,498 L663,511 Z", dirt),
  line("M608,411 L679,498 L663,511 L573,450")
)

tail <- line(paste(
  "M333,354 C323,349 314,343 310,335",
  "M327,289 C308,289 297,300 297,316 C297,328 304,335 313,335",
  "C323,335 329,328 329,318"
))

# The far ear sits behind the head, so it comes before the body
far_ear <- c(
  fill("M586,223 C598,207 610,197 625,191 C633,206 638,224 636.5,252 Z"),
  line("M586,223 C598,207 610,197 625,191 C633,206 638,224 636.5,252")
)

# Body, head, and the two near legs are one shape. Its outline is drawn in
# pieces: the back and hind leg up to the thigh, the belly, the front leg, and
# the chest up to the chin.
body <- c(
  fill(paste(
    "M490,271 C472,290 455,294.5 436,294.5 C390,294.5 368,305 350,330",
    "C335,352 332,375 332,400 C333,425 332,434 313,449 L282,532 L299,543",
    "L340,484 C375,476 403,465 416,442 C436,460 470,465 497,461",
    "L585,546 H610 L566,438 C585,424 597,412 606,397 C630,388 650,380 674,367",
    "L674,295 L656,288 C640,256 615,224 570,224.5 L556,225 Z"
  )),
  fill("M291,508 L318,516 L299,543 L282,532 Z", dirt),
  fill("M564,524 L594,512 L610,546 H585 Z", dirt),
  line(paste(
    "M490,271 C472,290 455,294.5 436,294.5 C390,294.5 368,305 350,330",
    "C335,352 332,375 332,400 C333,425 332,434 313,449 L282,532 L299,543",
    "L340,484 C375,476 403,465 416,435"
  )),
  line("M415,448 C436,460 468,465 499,461"),
  line("M495,448 L585,546 H610 L560,437"),
  line("M566,439 C585,424 597,412 606,397 C630,388 650,380 674,367"),
  line("M556,225 L570,224.5 C612,224 636,252 656,288")
)

near_ear <- c(
  fill(paste(
    "M511,278 C480,262 471,235 471,207 C471,195 472,185 475,177",
    "C500,182 518,188 531,200 C546,214 554,234 556.5,252 Z"
  )),
  line(paste(
    "M511,278 C480,262 471,235 471,207 C471,195 472,185 475,177",
    "C500,182 518,188 531,200 C546,214 554,234 556.5,252"
  ))
)

snout <- paste(
  "M673,295 C683,292 690,294 695,301 C703,313 709,328 709,343",
  "C709,358 697,364 680,364.5 C662,365 651,358 651,342",
  "C651,326 662,309 673,295 Z"
)
face <- c(
  line("M652,291 L675,293"),
  line("M614.5,362 C626,369 640,373 662,371"),
  fill(snout),
  line(snout),
  sprintf(
    '<ellipse cx="%s" cy="%s" rx="%s" ry="%s" fill="%s" stroke="none"/>',
    c(591.5, 672.5, 690),
    c(302, 334, 333),
    c(10.5, 4, 4),
    c(10.5, 11, 11),
    dirt
  )
)

# The letters of the name. The two f's share their crossbar.
name <- c(
  t = paste(
    "M225.5,623.5 L254.5,618.5 V655 H283.5 V677 H254.5 V729",
    "C254.5,740 260,745 270,745 C275,745 279,744.3 282.5,743 V763.5",
    "C276,766 269,767.5 261,767.5 C237,767.5 225.5,755 225.5,732",
    "V677 H203.5 V655 H225.5 Z"
  ),
  r = paste(
    "M302,655 H330 V673 C337,660 348,653 362,653",
    "C366,653 370,653.5 372.5,654.5 L372,681.5 C368,680.5 363,680 359,680",
    "C341,680 330.5,690 330.5,709",
    "V765.5 H302 Z"
  ),
  u = paste(
    "M385.5,655 H414.5 V720 C414.5,737 422,746 435,746",
    "C451,746 461.5,735 461.5,718 V655 H490.5 V765.5 H462 V749",
    "C454,761 442,767.5 425,767.5 C399,767.5 385.5,752 385.5,725 Z"
  ),
  ff = paste(
    "M526.5,765.5 V677 H506.5 V655 H526.5 V645",
    "C526.5,621 541,610 568,610 H584 V632 H573 C561,632 555.5,637 555.5,648",
    "V655 H608.5 V645 C608.5,621 623,610 650,610 H664.5 V632 H655",
    "C643,632 637.5,637 637.5,648 V655 H664.5 V677 H637.5 V765.5 H608.5",
    "V677 H555.5 V765.5 Z"
  ),
  l = "M680,610 H709 V765.5 H680 Z",
  e = paste(
    "M828,717 H754.5 C756,737 768,747.5 788,747.5 C801,747.5 812,744 824.5,734",
    "V757 C812,764.5 799,767.5 783,767.5 C746,767.5 724.5,746 724.5,711",
    "C724.5,676 745,653 779,653 C810,653 828,673 828,705 Z",
    "M755,698.5 H801.5 C801.5,682 793,673 780,673 C766,673 756,683 755,698.5 Z"
  )
)

# Pig and name are drawn in the pixel coordinates of logo_orig.png. This puts
# them where they belong in the hex, with the pig moved right to be centered.
place <- function(x, shapes, attrs = "") {
  c(
    sprintf(
      '<g transform="translate(260,300) scale(0.608) translate(%s,-513.5)" %s>',
      -x,
      attrs
    ),
    shapes,
    "</g>"
  )
}

svg <- c(
  paste(
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 520 600"',
    'width="520" height="600">'
  ),
  "<defs>",
  sprintf('<clipPath id="hex"><polygon points="%s"/></clipPath>', hexs),
  "</defs>",
  '<g clip-path="url(#hex)">',
  sprintf('<rect width="520" height="600" fill="%s"/>', meadow),
  sprintf('<rect y="336" width="520" height="264" fill="%s"/>', dirt),
  place(
    500,
    c(far_legs, tail, far_ear, body, near_ear, face),
    sprintf(
      paste(
        'fill="none" stroke="%s" stroke-width="15"',
        'stroke-linecap="round" stroke-linejoin="round"'
      ),
      dirt
    )
  ),
  place(515.75, fill(name), 'fill-rule="evenodd"'),
  "</g>",
  sprintf(
    paste(
      '<polygon points="%s" fill="none" stroke="%s" stroke-width="16"',
      'stroke-linejoin="round"/>'
    ),
    hexs,
    border
  ),
  "</svg>"
)

# Write logo to disk: logo.png at the size of usethis::use_logo(), which ships
# with the package, and logo-large.png for print, which .Rbuildignore keeps out
svg_path <- tempfile(fileext = ".svg")
writeLines(svg, svg_path)
rsvg::rsvg_png(svg_path, "man/figures/logo.png", width = 240)
rsvg::rsvg_png(svg_path, "man/figures/logo-large.png", width = 1040)

# The Shiny app can only serve images from its own www folder
file.copy(
  "man/figures/logo.png",
  "inst/apps/truffle/www/logo.png",
  overwrite = TRUE
)
