The LLM performed no better than chance and much worse than both cosine-similarity classifiers.

On our 34 sampled right-left pairs, the LLM answered "different" every time. This gave a sensitivity of 0, since it missed the only true match, and a specificity of 1. Its accuracy was 97.1%, but its balanced accuracy was only 0.5. This is no better than a trivial rule that always predicts "different", and on this subset the predictions match those of the cosine classifier at T = 0.5. As a hard classifier, the LLM corresponds to a single point at (0, 0) on the ROC plot, which gives it an effective AUC of 0.5.

Right-left cosine classifier:
Because the LLM was tested only on right-left pairs, the right-left classifier is the fairest comparison. ... 
