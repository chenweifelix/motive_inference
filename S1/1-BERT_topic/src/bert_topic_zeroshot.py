# Due to ethical and legal concerns, we are unable to share the raw text data used in this analysis.
# Yet, below we still provide the code used to fit our BERTopic model. 
# We also provided to code to read in pre-fitted model and extract topic information.

from bertopic import BERTopic

# Read in pre-fitted model 
model_out_path = "S1/1-BERT_topic/out"
topic_model = BERTopic.load(model_out_path) # Load pre-fitted model
df_topic = topic_model.get_topic_info()
print(df_topic) # Representative documents (raw text) are only available after fitting the model, they were not saved as part of the model file 
n_doc_classifed = df_topic.Count[1:].sum()
n_doc = df_topic.Count.sum()
print(f"Number of documents classified into topics: {n_doc_classifed} out of {n_doc} total documents")
print(f"Proportion of documents classified into topics: {n_doc_classifed/n_doc:.2%}")


### BELOW CAN'T BE RUN WITHOUT RAW TEXT DATA ###
# # Code for fitting the model -----
# from umap import UMAP
# import sys
# from pathlib import Path
# module_path = Path("S1/1-BERT_topic/src").resolve()
# sys.path.append(str(module_path))
# from gpt_representation import *
# import random
# import numpy as np

# # Ensure reproducibility -----
# seed = 1234
# random.seed(seed)
# np.random.seed(seed)
# umap_model = UMAP(random_state=seed)

# df = pd.read_csv("S1/1-BERT_topic/data/df_topic_model.csv") # Raw text data cannot be shared
# docs = df['mot_text']

# # Define a number of topics that we think are in the documents
# hedonic = "feel more pleasant, feel less unpleasant, cope with feelings, vent, complain, let off steam, seek validations, share emotional burden, look for comfort from others, show strong emotions"
# c_hedonic = "make others feel less pleasant, make others feel more unpleasant, provoke anger, provoke guilt, provoke shame, create disturbance"
# reputational = "gain reputational rewards, gain attention, get likes, get shares, get status, be perceived as a good person, be perceived as a valuable member of their community, signal identity, signal superiority"
# behavioral = "raise awareness, educate others, inform others, sway opinions, change minds, persuade others, mobilize actions, call for a change, organize a movement"
# zeroshot_topic_list = [hedonic, c_hedonic, reputational, behavioral]

# topic_model = BERTopic(
#     embedding_model="thenlper/gte-large", 
#     min_topic_size=20,
#     zeroshot_topic_list=zeroshot_topic_list,
#     zeroshot_min_similarity=.80,
#     representation_model=openai_model,
#     calculate_probabilities=True,
#     umap_model=umap_model,
#     verbose=True
# ) 

# # Fit the model -----
# topics, probs = topic_model.fit_transform(docs) # Run if not already fitted

# model_out_path = "S1/1-BERT_topic/out"
# topic_model.save(model_out_path, serialization="safetensors", save_ctfidf=True, save_embedding_model="thenlper/gte-large") # Run if not already saved
# df_topic = topic_model.get_topic_info() 