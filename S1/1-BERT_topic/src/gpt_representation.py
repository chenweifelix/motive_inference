# Load libaries -----
import openai
from bertopic.representation import OpenAI
import os 
import dotenv

# 2. GPT API ------ 
dotenv.load_dotenv(dotenv.find_dotenv())
motive_stidy_key = os.getenv("MOTIVE_STUDY_KEY")
org_id = os.getenv("ORGID")

prompt_path = "S1/1-BERT_topic/data/prompt_represenation.txt"

with open(prompt_path, "r") as file:
    prompt = file.read()


## 2.1. Give key ------
client = openai.OpenAI(
  organization= org_id,
  api_key=motive_stidy_key
)

openai_model = OpenAI(client, model="gpt-4o-mini", exponential_backoff=True, chat=True, prompt=prompt) # Doesn't support changing the temperature 