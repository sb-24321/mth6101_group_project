How does the LLM perform in comparison to your initial models?

The LLM performed no better than chance and much worse than both cosine-similarity classifiers.

On our 34 sampled right-left pairs, the LLM answered "different" every time. This gave a sensitivity of 0, since it missed the only true match and a specificity of 1. Its accuracy was 97.1% but its balanced accuracy was only 0.5. This is no better than a trivial rule that always predicts "different" and on this subset the predictions match those of the cosine classifier at T = 0.5. Because the LLM gives only a hard "same" or "different" answer rather than a similarity score, it has no ROC curve of its own. Its sensitivity of 0 and specificity of 1 give a balanced accuracy of 0.5, which corresponds to an effective AUC of 0.5, the level expected from random guessing.

Right-left cosine classifier:
Because the LLM was tested only on right-left pairs, the right-left classifier is the fairest comparison. This classifier achieved an AUC of 0.941 over all 5282 eligible pairs, of which only 80 are true matches. Its behaviour depends heavily on the threshold. At the Youden threshold (T = 0.111), it found 87.5% of true matches but at the cost of 598 false positives, giving a precision of just 0.105. At the MCC/F1-optimal threshold (T = 0.304), it found 40% of matches with 38 false positives and at T=0.5 it found only 10%. On the 34-pair subset, the T=0.111 classifier was the only method to detect the true match.

Left-left cosine classifier:
The left-left classifier performs even better, with an AUC of 0.977 over 2641 pairs, 40 of which are true matches. At its Youden threshold (T = 0.0837), it found every true match but produced 431 false positives. At the MCC/F1-optimal threshold (T = 0.315), it found 67.5% of matches with only 20 false positives. It was more sensitive than the right-left classifier at each of the matched operating points we compared (Youden, MCC/F1, minimum error and T = 0.5) and the best MCC among the thresholds we tested (0.62) is well above that of the right-left classifier (0.42).

| Classifier | Sensitivity | Specificity | Precision | Accuracy |
|---|---|---|---|---|
| Left-left, T = 0.0837 (Youden) | 1.000 | 0.834 | 0.085 | 0.837 |
| Left-left, T = 0.315 (MCC/F1) | 0.675 | 0.992 | 0.574 | 0.988 |
| Left-left, T = 0.366 (min. error) | 0.525 | 0.997 | 0.724 | 0.990 |
| Left-left, T = 0.5 | 0.250 | 0.999 | 0.833 | 0.988 |
| Right-left, T = 0.111 (Youden) | 0.875 | 0.885 | 0.105 | 0.885 |
| Right-left, T = 0.304 (MCC/F1) | 0.400 | 0.993 | 0.457 | 0.984 |
| Right-left, T = 0.386 (min. error) | 0.275 | 0.997 | 0.611 | 0.986 |
| Right-left, T = 0.5 | 0.100 | 0.999 | 0.667 | 0.986 |
| LLM, right-left (34-pair subset) | 0 (0/1) | 1.00 (33/33) | NA | 0.971 |


These results also show why accuracy alone is misleading for this dataset. Only about 1.5% of pairs are true matches, so a classifier that always predicts "different" scores around 98.5% on both datasets. For example, the right-left classifier at T = 0.5 reaches 98.6% accuracy while finding only 10% of true matches and the left-left classifier at T = 0.5 reaches 98.8% while finding only a quarter. The LLM's 97.1% accuracy has the same effect. Sensitivity, precision and balanced measures such as MCC are therefore much more informative here.

Limitations: The 34-pair sample contained only one positive pair, so the LLM's sensitivity cannot be estimated precisely and the cosine results on this subset are similarly unreliable. The full-dataset results are therefore the more trustworthy benchmark. Nevertheless, we have no evidence that the LLM can distinguish between matches and non-matches because it gave the same answer for every pair.
