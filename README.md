\newpage

# Results

## Online attention and the statewide vote

El-Sayed received 52.56% of the statewide vote and Rogers received 45.44%. With short forms included, El-Sayed had 894 YouTube mentions and Rogers had 883. Google Trends favored Rogers. As Table 1 shows, YouTube came closer to the vote margin under the broader matching rule, although it substantially understated El-Sayed’s lead. Restricting YouTube matching to full names reversed the lead and made Google Trends the closer measure.

```{r tbl-margin}

comparison |>
  transmute(
    Measure = measure,
    "El-Sayed minus Rogers (pp)" = sprintf("%+.2f", margin),
    "Distance from the vote margin (pp)" = if_else(
      row_number() == 1, "—", sprintf("%.2f", difference)
    )
  ) |>
  knitr::kable(align = c("l", "r", "r"), caption = "Online attention and the statewide vote margin")
```

*Note.* pp = percentage points. Differences were computed before rounding.

```{r fig-margin, fig.cap="\"Comparison of the signed margins. Positive values favor El-Sayed.\"", fig.width=7, fig.height=2.65}

comparison |>
  mutate(measure = fct_rev(factor(measure, levels = measure))) |>
  ggplot(aes(margin, measure)) +
  geom_vline(xintercept = 0, color = "#9CA3AF") +
  geom_point(aes(color = measure == "Official statewide vote"), size = 3) +
  geom_text(aes(label = sprintf("%+.2f", margin)), hjust = 1.35, size = 3.3) +
  scale_color_manual(values = c("TRUE" = "#99540A", "FALSE" = "#196478"), guide = "none") +
  scale_x_continuous(limits = c(-67, 13), breaks = seq(-60, 10, 10)) +
  labs(x = "El-Sayed share minus Rogers share (percentage points)", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank())
```

## Stance in sampled YouTube comments

In the El-Sayed sample, 19 comments expressed support and 16 expressed opposition. Nine expressed no clear stance, and six were unclear. In the Rogers sample, five expressed support, 33 expressed opposition, six expressed no clear stance, and six were unclear (Figure 2).

```{r fig-stance, fig.cap="\"Candidate stance among 50 sampled comments per candidate.\"", fig.width=7, fig.height=2.55}

ggplot(stance_counts, aes(share, candidate, fill = stance, group = stance)) +
  geom_col(width = 0.56) +
  geom_text(
    aes(x = label_x, label = scales::percent(share, accuracy = 1),
        color = stance == "No clear stance"),
    size = 3.5, show.legend = FALSE
  ) +
  scale_color_manual(values = c("FALSE" = "white", "TRUE" = "#111827")) +
  scale_fill_manual(values = c(
    "Support" = "#0A5CA1", "Oppose" = "#AC4800",
    "No clear stance" = "#A9AFB7", "Unclear" = "#454D57"
  )) +
  scale_x_continuous(labels = scales::label_percent(), breaks = seq(0, 1, 0.25),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Share of sampled comments", y = NULL, fill = NULL) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom", panel.grid.major.y = element_blank())
```

## What commenters discussed

*Trump* ranked first in the Rogers-only group, with *liar*, *lying*, and *lies* ranked third through fifth. In the El-Sayed-only group, *win* ranked first. The `r win_count` comments containing *win* or *winner* included expressions of support, predictions of victory or defeat, and assessments of debate performance. The review of `r length(trump_ids)` Rogers-only comments containing *Trump* identified `r link_count` that directly linked the two politicians. Of those, `r link_oppose_count` expressed opposition to Rogers.

```{r fig-tfidf, fig.cap="\"Five highest-ranked terms by mean TF-IDF within each candidate-mention group.\"", fig.width=7, fig.height=3.45}

top_terms |>
  group_by(group) |>
  slice_head(n = 5) |>
  ungroup() |>
  ggplot(aes(mean_tfidf, reorder_within(word, mean_tfidf, group))) +
  geom_col(fill = "#39749D", width = 0.7) +
  facet_wrap(~ group, scales = "free_y", ncol = 2) +
  scale_y_reordered() +
  labs(x = "Mean TF-IDF", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.y = element_blank())
```

# Discussion

Late polls showed El-Sayed ahead. RealClearPolling’s final head-to-head average put his lead at 5.3 percentage points (RealClearPolling, n.d.). The near tie in YouTube mentions describes a different aspect of the race from the voting intentions measured by polls.

Some commenters called Rogers a “rubber stamp” for Trump, using their relationship to question Rogers’s independence. This criticism contributed to Rogers’s share of attention. The example illustrates Schober et al.’s (2016) distinction between voluntary online expression and responses to direct survey questions. Counting supportive comments would measure public expressions of support. Its relationship to the vote would depend on who chose to comment.

The YouTube sample covered three local news outlets, and commenters’ locations and voting eligibility were unknown. Full-name matching can miss shortened references, while shorter forms can introduce ambiguity. The Google Trends comparison used one pair of search terms. The stance sample was small, and the exploratory AI-assisted coding was not independently validated. This study compared the indicators retrospectively in one election. Evaluating their predictive performance would require applying consistent rules across additional elections.

# Conclusion

In this election, YouTube mentions came closer to the statewide vote margin when the count included common short forms. When matching was limited to full names, Google Trends came closer. Which measure better tracked the vote depended on how candidate mentions were counted.

# References

Google. (n.d.). *FAQ about Google Trends data*. Google Trends Help. [Documentation](https://support.google.com/trends/answer/4365533)

Google. (2026a, December 3). *Method: commentThreads.list*. Google for Developers. [Documentation](https://developers.google.com/youtube/data/reference/rest/v3/commentThreads/list)

Google. (2026b, December 3). *Method: search.list*. Google for Developers. [Documentation](https://developers.google.com/youtube/data/reference/rest/v3/search/list)

Michigan Department of State. (2026). *November 3, 2026 general election results* [Data set]. [Official statewide results](https://mvic.sos.state.mi.us/votehistory/Index?electionDate=11-3-2026&type=C)

RealClearPolling. (n.d.). *2026 Michigan Senate race polls*. Retrieved December 12, 2026, from [RealClearPolling](https://www.realclearpolling.com/elections/senate/2026/michigan).

Schober, M. F., Pasek, J., Guggenheim, L., Lampe, C., & Conrad, F. G. (2016). Social media analyses for social measurement. *Public Opinion Quarterly, 80*(1), 180–211. [https://doi.org/10.1093/poq/nfv048](https://doi.org/10.1093/poq/nfv048)

Silge, J., & Robinson, D. (2016). tidytext: Text mining and analysis using tidy data principles in R. *Journal of Open Source Software, 1*(3), 37. [https://doi.org/10.21105/joss.00037](https://doi.org/10.21105/joss.00037)

\newpage

# Appendix. YouTube Search Queries

- &quot;Abdul El-Sayed&quot; &quot;Michigan Senate&quot;
- &quot;Abdul El-Sayed&quot; election
- &quot;Abdul El-Sayed&quot; Michigan
- &quot;Mike Rogers&quot; &quot;Michigan Senate&quot;
- &quot;Mike Rogers&quot; election
- &quot;Mike Rogers&quot; Michigan
- &quot;Michigan Senate election&quot; 2026
- &quot;Michigan Senate race&quot; 2026
- &quot;Michigan Senate debate&quot; 2026
- &quot;El-Sayed&quot; &quot;Mike Rogers&quot;
