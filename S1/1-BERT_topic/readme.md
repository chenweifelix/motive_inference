This folder contains the code to read in the pre-fitted BERTopic model. Due to ethical and legal considerations, we are not able to share the raw data to fit the model. Yet, we still provide the code we used to fit the model, so that researchers with access to similar data can replicate our approach.

There are two scripts in this folder:
1. `gpt_representation.py`: The script sets up the represetation model using OpenAI's GPT4o-mini. For this script to work, one needs to have access to OpenAI's API. Please set up your OpenAI API key and replace your own key in the script if you wish to use this represetation model.
2. `bert_topic_zeroshot.py`: The script fits the BERTopic model. But again, because we can't share the raw data, we commented out the lines to fit the model and included lines to load the pre-fitted model instead.


