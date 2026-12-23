module Demo (Answer (..)) where

-- Only the x-c2hs-header field of the package gives the header of answer_t.
{#enum answer_t as Answer {underscoreToCase}#}
