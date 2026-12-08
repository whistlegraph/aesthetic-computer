# Slide-dressing

Slide-dressing is a post-production pass that uses a finished slide as the visual input to GPT Image. A colored-pencil drawing can show the tool, gesture or object behind a claim. The editable slide remains the master.

1. Render one slide at its delivery aspect ratio. Choose an area with room for the illustration. Measure its bounds as percentages from the left and top edges.
2. Attach the rendered slide to GPT Image. Use the prompt below with a concrete subject, palette and placement.
3. Compare the result with the source. For a PDF or an editable deck, crop the illustration and place it at the same coordinates over the source. This preserves searchable text, exact figures, logos, screenshots and links.
4. Render the assembled page. Inspect at full size for stray marks and at 10% for hierarchy. Check caption baselines, margins and gutters against the original. Keep the drawing if the audience can still read the claim and see its evidence.

## Prompt template

> Dress this rendered slide with a colored-pencil illustration of [subject and action]. Place the entire drawing inside [left–right]% of the slide width and [top–bottom]% of its height, measured from the upper left. Use [palette] on [background]. Keep the composition, wording, numbers, lettering, evidence and footer exactly as supplied. Add only the drawing. Return the entire slide at its original aspect ratio.
