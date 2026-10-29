# Print a large red warning in the knitted html.
# text is one sentence. The chunk that calls this needs results = "asis".

large_warning <- function(text) {
  cat(paste0(
    '<div style="background-color:#8B0000; color:#ffffff; padding:28px; margin:18px 0; border:4px solid #000000;">',
    '<p style="font-size:32px; font-weight:700; margin:0 0 12px 0;">WARNING</p>',
    '<p style="font-size:22px; line-height:1.4; margin:0;">', text, "</p>",
    "</div>"
  ))
}
