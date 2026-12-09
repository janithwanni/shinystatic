import csv


class Acc:
    def __init__(self):
        self.n = 0

    def add(self, k):
        self.n += k
        return self.n


def csv_total(path, column):
    with open(path) as f:
        return sum(float(row[column]) for row in csv.DictReader(f))
